{- |
Module      : GeniusYield.TxBuilder.Class
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.TxBuilder.Class (
  MonadError (..),
  MonadRandom (..),
  GYTxGameMonad (..),
  GYTxMonad (..),
  signTxBodyImpl,
  signTxBodyWithStakeImpl,
  GYTxBuilderMonad (..),
  GYTxQueryMonad (..),
  GYTxSpecialQueryMonad (..),
  GYTxUserQueryMonad (..),
  GYTxSkeleton (..),
  GYTxSkeletonRefIns (..),
  buildTxBody,
  buildTxBodyWithExtraConfiguration,
  buildSubTxBody,
  buildSubTxBodyWithStrategy,
  buildSubTxBodyWithExtraConfiguration,
  subTxBalance,
  buildTxBodyParallel,
  buildTxBodyChaining,
  waitNSlots,
  waitNSlots_,
  waitUntilSlot_,
  submitTx_,
  submitTxConfirmed,
  submitTxConfirmed_,
  submitTxConfirmed',
  submitTxConfirmed'_,
  submitTxBody,
  submitTxBody_,
  submitTxBodyConfirmed,
  submitTxBodyConfirmed_,
  signAndSubmitConfirmed,
  signAndSubmitConfirmed_,
  awaitTxConfirmed,
  gyTxSkeletonRefInsToList,
  gyTxSkeletonRefInsSet,
  lookupDatum',
  utxoAtTxOutRef',
  utxoAtTxOutRefWithDatum',
  someUTxOWithoutRefScript,
  slotToBeginTime,
  slotToEndTime,
  enclosingSlotFromTime,
  enclosingSlotFromTime',
  slotToEpoch,
  epochToBeginSlot,
  scriptAddress,
  scriptAddress',
  addressFromText',
  addressFromPlutusM,
  addressFromPlutusHushedM,
  addressFromPlutus',
  addressToPubKeyHash',
  addressToPubKeyHashIO,
  addressToValidatorHash',
  addressToValidatorHashIO,
  valueFromPlutus',
  valueFromPlutusIO,
  makeAssetClass',
  makeAssetClassIO,
  assetClassFromPlutus',
  tokenNameFromPlutus',
  txOutRefFromPlutus',
  datumHashFromPlutus',
  pubKeyHashFromPlutus',
  advanceSlot',
  utxosDatums,
  utxosDatumsPure,
  utxosDatumsPureWithOriginalDatum,
  utxoDatum,
  utxoDatumPure,
  utxoDatumPureWithOriginalDatum,
  utxoDatumHushed,
  utxoDatumPureHushed,
  utxoDatumPureHushedWithOriginalDatum,
  utxoDatum',
  utxoDatumPure',
  utxoDatumPureWithOriginalDatum',
  mustHaveInput,
  mustHaveRefInput,
  mustHaveOutput,
  mustHaveOptionalOutput,
  mustHaveTxMetadata,
  mustHaveVotingProcedures,
  mustHaveProposalProcedure,
  mustHaveProposalProcedures,
  mustBeGuardedBy,
  mustHaveDirectDeposit,
  mustHaveAccountBalance,
  mustHaveStartingAccountBalance,
  mustHaveSubTx,
  mustHaveTopLevelGuard,
  mustMint,
  mustHaveWithdrawal,
  mustHaveCertificate,
  mustBeSignedBy,
  isInvalidBefore,
  isInvalidAfter,
  mustHaveDonation,
  gyLogDebug',
  gyLogInfo',
  gyLogWarning',
  gyLogError',
  skeletonToRefScriptsORefs,
  wrapReqWithTimeLog,
  wt,
  GYTxBodyContent (..),
  obtainTxBodyContentBuildTx,
  obtainTxBodyContentBuildTx',
) where

import Cardano.Api qualified as CApi
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Api qualified as Ledger
import Control.Lens ((^.))
import Control.Monad.Except (MonadError (..), liftEither)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Random (
  MonadRandom (..),
  RandT,
  lift,
 )
import Control.Monad.Reader (ReaderT)
import Control.Monad.State.Lazy qualified as Lazy
import Control.Monad.State.Strict qualified as Strict
import Control.Monad.Writer.CPS qualified as CPS
import Control.Monad.Writer.Lazy qualified as Lazy
import Control.Monad.Writer.Strict qualified as Strict
import Data.Default (Default, def)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, maybeToList)
import Data.Set qualified as Set
import Data.Text qualified as Txt
import Data.Time (diffUTCTime, getCurrentTime)
import Data.Word (Word64)
import GHC.Stack (withFrozenCallStack)
import GeniusYield.Imports hiding (toList)
import GeniusYield.Transaction
import GeniusYield.Transaction.BodyContent
import GeniusYield.Transaction.Common (GYTxDijkstraFeatures (..), GYTxExtraConfiguration)
import GeniusYield.Transaction.SubTx (subTxRegisteredPools, subTxsBalance)
import GeniusYield.TxBuilder.Common
import GeniusYield.TxBuilder.Errors
import GeniusYield.TxBuilder.Query.Class
import GeniusYield.TxBuilder.User
import GeniusYield.Types
import GeniusYield.Types.TxCert.Internal (GYTxCert (..))
import PlutusLedgerApi.V1 qualified as Plutus (
  Address,
  DatumHash,
  FromData (..),
  PubKeyHash,
  TokenName,
  TxOutRef,
  Value,
 )
import PlutusLedgerApi.V1.Value qualified as Plutus (AssetClass)

-- NOTE: The 'Default (TxBuilderStrategy m)' constraint is not necessary, but it is usually desired everytime
-- someone is building transactions with the below machinery.

{- | Class of monads for building transactions. This can be default derived if the requirements are met.
Specifically, set 'TxBuilderStrategy' to 'GYCoinSelectionStrategy' if you wish to use the default in-house
transaction building implementation.
-}
class (Default (TxBuilderStrategy m), GYTxSpecialQueryMonad m, GYTxUserQueryMonad m) => GYTxBuilderMonad m where
  type TxBuilderStrategy m :: Type
  type TxBuilderStrategy m = GYCoinSelectionStrategy

  {- | The most basic version of 'GYTxSkeleton' builder.

    == NOTE ==
    This is not meant to be called multiple times with several 'GYTxSkeleton's before submission.
    Because the balancer will end up using the same utxos across the different txs.

    Consider using 'buildTxBodyParallel' or 'buildTxBodyChaining' instead.
  -}
  buildTxBodyWithStrategy :: forall v. TxBuilderStrategy m -> GYTxSkeleton v -> m GYTxBody
  default buildTxBodyWithStrategy ::
    forall v.
    (MonadRandom m, TxBuilderStrategy m ~ GYCoinSelectionStrategy) =>
    TxBuilderStrategy m ->
    GYTxSkeleton v ->
    m GYTxBody
  buildTxBodyWithStrategy = buildTxBodyWithStrategy'

  buildTxBodyWithStrategyAndExtraConfiguration :: forall v. TxBuilderStrategy m -> GYTxExtraConfiguration v -> GYTxSkeleton v -> m GYTxBody
  default buildTxBodyWithStrategyAndExtraConfiguration ::
    forall v.
    (MonadRandom m, TxBuilderStrategy m ~ GYCoinSelectionStrategy) =>
    TxBuilderStrategy m ->
    GYTxExtraConfiguration v ->
    GYTxSkeleton v ->
    m GYTxBody
  buildTxBodyWithStrategyAndExtraConfiguration = buildTxBodyWithStrategyAndExtraConfiguration'

  {- | Builds a transaction that another one can carry, see [CIP-0118](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0118). Sign it with 'signGYSubTxBody' and pass it on, or add it to a skeleton with 'mustHaveSubTx'.

    It has no fee. The first value is what it leaves over for the other transactions of the bundle, the second is what it lacks and gets from them. For example, an offer of a token for 10 ada leaves over the token and has an output with the 10 ada, which it lacks.

    Inputs are added and change is returned as in 'buildTxBodyWithStrategy'. Scripts that it needs must come from the skeleton, even if another transaction of the bundle has them too.

    The budgets of its scripts are calculated as if it were the first transaction of the bundle. The mappers of the extra configuration are used, but not its era and its UTxO for fees. The last mapper may not change what the transaction leaves over.

    __Whoever gets hold of the signed transaction can use it__, until one of its inputs is spent or its validity ends. So set an end with 'isInvalidAfter', and use 'mustHaveTopLevelGuard' to limit who can carry it.
  -}
  buildSubTxBodyWithStrategyAndExtraConfiguration :: forall v. VersionIsGreaterOrEqual v 'PlutusV4 => TxBuilderStrategy m -> GYTxExtraConfiguration v -> GYValue -> GYValue -> GYTxSkeleton v -> m GYSubTxBody
  default buildSubTxBodyWithStrategyAndExtraConfiguration ::
    forall v.
    (MonadRandom m, TxBuilderStrategy m ~ GYCoinSelectionStrategy) =>
    TxBuilderStrategy m ->
    GYTxExtraConfiguration v ->
    GYValue ->
    GYValue ->
    GYTxSkeleton v ->
    m GYSubTxBody
  buildSubTxBodyWithStrategyAndExtraConfiguration = buildSubTxBodyWithStrategyAndExtraConfiguration'

  {- | A multi 'GYTxSkeleton' builder. The result containing built bodies must be in the same order as the skeletons.

    This does not perform chaining, i.e does not use utxos created by one of the given transactions in the next one.
    However, it does ensure that the balancer does not end up using the same own utxos when building multiple
    transactions at once.

    This supports failure recovery by utilizing 'GYTxBuildResult'.
  -}
  buildTxBodyParallelWithStrategy :: forall v. TxBuilderStrategy m -> [GYTxSkeleton v] -> m GYTxBuildResult
  default buildTxBodyParallelWithStrategy ::
    forall v.
    (MonadRandom m, TxBuilderStrategy m ~ GYCoinSelectionStrategy) =>
    TxBuilderStrategy m ->
    [GYTxSkeleton v] ->
    m GYTxBuildResult
  buildTxBodyParallelWithStrategy = buildTxBodyParallelWithStrategy'

  {- | A chaining 'GYTxSkeleton' builder. The result containing built bodies must be in the same order as the skeletons.

    This will perform chaining, i.e it will use utxos created by one of the given transactions, when building the next one.

    This supports failure recovery by utilizing 'GYTxBuildResult'.
  -}
  buildTxBodyChainingWithStrategy :: forall v. TxBuilderStrategy m -> [GYTxSkeleton v] -> m GYTxBuildResult
  default buildTxBodyChainingWithStrategy ::
    forall v.
    (MonadRandom m, TxBuilderStrategy m ~ GYCoinSelectionStrategy) =>
    TxBuilderStrategy m ->
    [GYTxSkeleton v] ->
    m GYTxBuildResult
  buildTxBodyChainingWithStrategy = buildTxBodyChainingWithStrategy'

-- | 'buildTxBodyWithStrategy' with the default coin selection strategy.
buildTxBody :: forall v m. GYTxBuilderMonad m => GYTxSkeleton v -> m GYTxBody
buildTxBody = buildTxBodyWithStrategy def

-- | 'buildTxBodyWithStrategyAndExtraConfiguration' with the default coin selection strategy.
buildTxBodyWithExtraConfiguration :: forall v m. GYTxBuilderMonad m => GYTxExtraConfiguration v -> GYTxSkeleton v -> m GYTxBody
buildTxBodyWithExtraConfiguration = buildTxBodyWithStrategyAndExtraConfiguration def

-- | 'buildSubTxBodyWithStrategyAndExtraConfiguration' with the default coin selection strategy and no extra configuration. The first value is what the transaction leaves over for the others, the second is what it lacks.
buildSubTxBody :: forall v m. (GYTxBuilderMonad m, VersionIsGreaterOrEqual v 'PlutusV4) => GYValue -> GYValue -> GYTxSkeleton v -> m GYSubTxBody
buildSubTxBody = buildSubTxBodyWithStrategy def

-- | 'buildSubTxBodyWithStrategyAndExtraConfiguration' with no extra configuration.
buildSubTxBodyWithStrategy :: forall v m. (GYTxBuilderMonad m, VersionIsGreaterOrEqual v 'PlutusV4) => TxBuilderStrategy m -> GYValue -> GYValue -> GYTxSkeleton v -> m GYSubTxBody
buildSubTxBodyWithStrategy cstrat = buildSubTxBodyWithStrategyAndExtraConfiguration cstrat def

-- | 'buildSubTxBodyWithStrategyAndExtraConfiguration' with the default coin selection strategy.
buildSubTxBodyWithExtraConfiguration :: forall v m. (GYTxBuilderMonad m, VersionIsGreaterOrEqual v 'PlutusV4) => GYTxExtraConfiguration v -> GYValue -> GYValue -> GYTxSkeleton v -> m GYSubTxBody
buildSubTxBodyWithExtraConfiguration = buildSubTxBodyWithStrategyAndExtraConfiguration def

-- | 'buildTxBodyParallelWithStrategy' with the default coin selection strategy.
buildTxBodyParallel :: forall v m. GYTxBuilderMonad m => [GYTxSkeleton v] -> m GYTxBuildResult
buildTxBodyParallel = buildTxBodyParallelWithStrategy def

-- | 'buildTxBodyChainingWithStrategy' with the default coin selection strategy.
buildTxBodyChaining :: forall v m. GYTxBuilderMonad m => [GYTxSkeleton v] -> m GYTxBuildResult
buildTxBodyChaining = buildTxBodyChainingWithStrategy def

-- | Class of monads for interacting with the blockchain using transactions.
class GYTxBuilderMonad m => GYTxMonad m where
  {- | Sign a transaction body with the user payment key to produce a transaction with witnesses.

  /Note:/ The key is not meant to be exposed to the monad, so it is only held
  within the closure that signs a given transaction.
  It is recommended to use 'signGYTxBody' and similar to implement this method.
  -}
  signTxBody :: GYTxBody -> m GYTx

  {- | Sign a transaction body with the user payment key AND user stake key to produce
  a transaction with witnesses.
  If the user wallet does not have a stake key, this function should be equivalent to
  'signTxBody'.

  See note on 'signTxBody'
  -}
  signTxBodyWithStake :: GYTxBody -> m GYTx

  {- | Submit a fully built transaction to the chain.
  Use 'buildTxBody' to build a transaction body, and 'signGYTxBody' to
  sign it before submitting.

  /Note:/ Changes made to the chain by the submitted transaction may not be reflected immediately,
  see 'awaitTxConfirmed'.

  /Law:/ 'someUTxO' calls made after a call to 'submitTx' may return previously returned UTxOs
  if they were not affected by the submitted transaction.
  -}
  submitTx :: GYTx -> m GYTxId

  {- | Wait for a _recently_ submitted transaction to be confirmed.

  /Note:/ If used on a transaction submitted long ago, the behavior is undefined.

  /Law:/ Queries made after a call to 'awaitTxConfirmed'' should reflect changes made to the chain
  by the identified transaction.
  -}
  awaitTxConfirmed' :: GYAwaitTxParameters -> GYTxId -> m ()

signTxBodyImpl :: GYTxMonad m => m GYSomePaymentSigningKey -> GYTxBody -> m GYTx
signTxBodyImpl kM txBody = signGYTxBody txBody . (: []) <$> kM

signTxBodyWithStakeImpl ::
  GYTxMonad m =>
  m (GYSomePaymentSigningKey, Maybe GYSomeStakeSigningKey) ->
  GYTxBody ->
  m GYTx
signTxBodyWithStakeImpl kM txBody = (\(pKey, sKey) -> signGYTxBody txBody $ GYSomeSigningKey pKey : maybeToList (GYSomeSigningKey <$> sKey)) <$> kM

-- | Class of monads that can simulate a "game" between different users interacting with transactions.
class (GYTxMonad (TxMonadOf m), GYTxSpecialQueryMonad m) => GYTxGameMonad m where
  -- | Type of the supported 'GYTxMonad' instance that can participate within the "game".
  type TxMonadOf m = (r :: Type -> Type) | r -> m

  -- TODO: Maybe introduce a user generation config type that this function can take?

  {- | Create a new user within the chain. This does not fund the user. See "GeniusYield.Test.Utils.createUserWithLovelace"
      or "GeniusYield.Test.Utils.createUserWithAssets".

      This _must not_ fund the user.
      Note: The generated user may be arbitrarily complex. i.e may have zero or more stake keys (and thus one or more addresses).
  -}
  createUser :: m User

  -- | Lift the supported 'GYTxMonad' instance into the game, as a participating user wallet.
  asUser :: User -> TxMonadOf m a -> m a

{- Note [Higher order effects, TxMonadOf, and GYTxGameMonad]

'GYTxGameMonad' is designed to give the implementor two choices: either make it a different data type
from its associated 'GYTxMonad' instance (such is the case for 'GYTxGameMonadIO' and 'GYTxMonadIO'), or
make the same data type a 'GYTxMonad' and 'GYTxGameMonad'.

The former would not be possible if 'GYTxGameMonad' was subsumed into 'GYTxMonad', or if the 'TxMonadOf' type family
was not present. Thus, both the separation and the type family are the result of a conscious design decision.

It's important to allow the former case since it avoids making 'asUser' a higher order effect, unconditionally. Higher
order effects can be problematic. If, in the future, we are to use a proper effect system - we'd like to avoid having to
deal with higher order effects wherever feasible.

As to why the type family is injective, the goal is to have a unique 'GYTxMonad' instance for each 'GYTxGameMonad'. This
makes type checking easier regardless of the implementation choice above. Thus, one can have a block of 'GYTxGameMonad' code
with a bunch of 'asUser' calls sprinkled in with blocks of 'GYTxMonad' code, and no extraneous type signatures would be necessary.
Just one type inference (or signature) on the top most call that runs the 'GYTxGameMonad' code block, and all the 'asUser' code blocks
will be automatically inferred.
-}

-- | > waitUntilSlot_ = void . waitUntilSlot
waitUntilSlot_ :: GYTxQueryMonad m => GYSlot -> m ()
waitUntilSlot_ = void . waitUntilSlot

-- | Wait until the chain tip has progressed by N slots.
waitNSlots :: GYTxQueryMonad m => Word64 -> m GYSlot
waitNSlots (slotFromWord64 -> n) = do
  -- FIXME: Does this need to be an absolute slot getter instead?
  currentSlot <- slotOfCurrentBlock
  waitUntilSlot . slotFromApi $ currentSlot `addSlots` n
 where
  addSlots = (+) `on` slotToApi

-- | > waitNSlots_ = void . waitNSlots
waitNSlots_ :: GYTxQueryMonad m => Word64 -> m ()
waitNSlots_ = void . waitNSlots

-- | > submitTx_ = void . submitTx
submitTx_ :: GYTxMonad m => GYTx -> m ()
submitTx_ = void . submitTx

-- | > submitTxConfirmed_ = void . submitTxConfirmed
submitTxConfirmed_ :: GYTxMonad m => GYTx -> m ()
submitTxConfirmed_ = void . submitTxConfirmed

-- | 'submitTxConfirmed'' with default tx waiting parameters.
submitTxConfirmed :: GYTxMonad m => GYTx -> m GYTxId
submitTxConfirmed = submitTxConfirmed' def

-- | > submitTxConfirmed'_ p = void . submitTxConfirmed' p
submitTxConfirmed'_ :: GYTxMonad m => GYAwaitTxParameters -> GYTx -> m ()
submitTxConfirmed'_ awaitParams = void . submitTxConfirmed' awaitParams

-- | Equivalent to a call to 'submitTx' and then a call to 'awaitTxConfirmed'' with submitted tx id.
submitTxConfirmed' :: GYTxMonad m => GYAwaitTxParameters -> GYTx -> m GYTxId
submitTxConfirmed' awaitParams tx = do
  txId <- submitTx tx
  awaitTxConfirmed' awaitParams txId
  pure txId

-- | Wait for a _recently_ submitted transaction to be confirmed, with default waiting parameters.
awaitTxConfirmed :: GYTxMonad m => GYTxId -> m ()
awaitTxConfirmed = awaitTxConfirmed' def

-- | > submitTxBody_ t = void . submitTxBody t
submitTxBody_ :: forall a m. (GYTxMonad m, ToShelleyWitnessSigningKey a) => GYTxBody -> [a] -> m ()
submitTxBody_ txBody = void . submitTxBody txBody

{- | Signs a 'GYTxBody' with the given keys and submits the transaction.
Equivalent to a call to 'signGYTxBody', followed by a call to 'submitTx'
-}
submitTxBody :: forall a m. (GYTxMonad m, ToShelleyWitnessSigningKey a) => GYTxBody -> [a] -> m GYTxId
submitTxBody txBody = submitTx . signGYTxBody txBody

-- | > submitTxBodyConfirmed_ t = void . submitTxBodyConfirmed t
submitTxBodyConfirmed_ :: (GYTxMonad m, ToShelleyWitnessSigningKey a) => GYTxBody -> [a] -> m ()
submitTxBodyConfirmed_ txBody = void . submitTxBodyConfirmed txBody

{- | Signs a 'GYTxBody' with the given keys, submits the transaction, and waits for its confirmation.
Equivalent to a call to 'signGYTxBody', followed by a call to 'submitTxConfirmed'.
-}
submitTxBodyConfirmed :: forall a m. (GYTxMonad m, ToShelleyWitnessSigningKey a) => GYTxBody -> [a] -> m GYTxId
submitTxBodyConfirmed txBody = submitTxConfirmed . signGYTxBody txBody

signAndSubmitConfirmed_ :: GYTxMonad m => GYTxBody -> m ()
signAndSubmitConfirmed_ = void . signAndSubmitConfirmed

signAndSubmitConfirmed :: GYTxMonad m => GYTxBody -> m GYTxId
signAndSubmitConfirmed txBody = signTxBody txBody >>= submitTxConfirmed

-------------------------------------------------------------------------------
-- Instances for useful transformers.
-------------------------------------------------------------------------------

{- Note [GYTxGameMonad instances for transformers]

No 'GYTxGameMonad' instances are provided for any transformer. This is intentional.
The design of 'GYTxGameMonad' has some intricate decisions. See note
"Higher order effects, TxMonadOf, and GYTxGameMonad" above.

Since 'TxMonadOf' is an injective type family, it is impossible to make transformer
instances in the likes of 'TxMonadOf (ReaderT env m) = TxMonadOf m'. Each 'GYTxGameMonad'
instance is expected to have its own unique 'GYTxMonad' instance. So
'GYTxGameMonad m => ReaderT env m' and 'GYTxGameMonad m => m' can't both use the same 'GYTxMonad'
instance.

The solution to this is to simply have a wrapper data type that brings generativity to the table.
Such as 'data ReaderTTxMonad m a = ReaderTTxMonad ((TxMonadOf m) a)' or similar. See
"GeniusYield.Test.FeeTracker.FeeTrackerGame" for a tutorial on how to do this.

Since these wrapper data types are usage specific, and 'GYTxGameMonad' instances are meant to be some
"overarching base" type, we do not provide these instances and users may define them if necessary.
-}

instance GYTxBuilderMonad m => GYTxBuilderMonad (RandT g m) where
  type TxBuilderStrategy (RandT g m) = TxBuilderStrategy m
  buildTxBodyWithStrategy x = lift . buildTxBodyWithStrategy x
  buildTxBodyWithStrategyAndExtraConfiguration x ec = lift . buildTxBodyWithStrategyAndExtraConfiguration x ec
  buildTxBodyParallelWithStrategy x = lift . buildTxBodyParallelWithStrategy x
  buildTxBodyChainingWithStrategy x = lift . buildTxBodyChainingWithStrategy x
  buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted = lift . buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted

instance GYTxMonad m => GYTxMonad (RandT g m) where
  signTxBody = lift . signTxBody
  signTxBodyWithStake = lift . signTxBodyWithStake
  submitTx = lift . submitTx
  awaitTxConfirmed' p = lift . awaitTxConfirmed' p

instance GYTxBuilderMonad m => GYTxBuilderMonad (ReaderT env m) where
  type TxBuilderStrategy (ReaderT env m) = TxBuilderStrategy m
  buildTxBodyWithStrategy x = lift . buildTxBodyWithStrategy x
  buildTxBodyWithStrategyAndExtraConfiguration x ec = lift . buildTxBodyWithStrategyAndExtraConfiguration x ec
  buildTxBodyParallelWithStrategy x = lift . buildTxBodyParallelWithStrategy x
  buildTxBodyChainingWithStrategy x = lift . buildTxBodyChainingWithStrategy x
  buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted = lift . buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted

instance GYTxMonad m => GYTxMonad (ReaderT env m) where
  signTxBody = lift . signTxBody
  signTxBodyWithStake = lift . signTxBodyWithStake
  submitTx = lift . submitTx
  awaitTxConfirmed' p = lift . awaitTxConfirmed' p

-------------------------------------------------------------------------------
-- Instances for less useful transformers, provided for completeness.
-- Many of these transformers are fundamentally riddled with issues.
--    See: https://github.com/haskell-effectful/effectful/blob/master/transformers.md
-------------------------------------------------------------------------------

instance GYTxBuilderMonad m => GYTxBuilderMonad (Strict.StateT s m) where
  type TxBuilderStrategy (Strict.StateT s m) = TxBuilderStrategy m
  buildTxBodyWithStrategy x = lift . buildTxBodyWithStrategy x
  buildTxBodyWithStrategyAndExtraConfiguration x ec = lift . buildTxBodyWithStrategyAndExtraConfiguration x ec
  buildTxBodyParallelWithStrategy x = lift . buildTxBodyParallelWithStrategy x
  buildTxBodyChainingWithStrategy x = lift . buildTxBodyChainingWithStrategy x
  buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted = lift . buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted

instance GYTxMonad m => GYTxMonad (Strict.StateT s m) where
  signTxBody = lift . signTxBody
  signTxBodyWithStake = lift . signTxBodyWithStake
  submitTx = lift . submitTx
  awaitTxConfirmed' p = lift . awaitTxConfirmed' p

instance GYTxBuilderMonad m => GYTxBuilderMonad (Lazy.StateT s m) where
  type TxBuilderStrategy (Lazy.StateT s m) = TxBuilderStrategy m
  buildTxBodyWithStrategy x = lift . buildTxBodyWithStrategy x
  buildTxBodyWithStrategyAndExtraConfiguration x ec = lift . buildTxBodyWithStrategyAndExtraConfiguration x ec
  buildTxBodyParallelWithStrategy x = lift . buildTxBodyParallelWithStrategy x
  buildTxBodyChainingWithStrategy x = lift . buildTxBodyChainingWithStrategy x
  buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted = lift . buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted

instance GYTxMonad m => GYTxMonad (Lazy.StateT s m) where
  signTxBody = lift . signTxBody
  signTxBodyWithStake = lift . signTxBodyWithStake
  submitTx = lift . submitTx
  awaitTxConfirmed' p = lift . awaitTxConfirmed' p

instance (GYTxBuilderMonad m, Monoid w) => GYTxBuilderMonad (CPS.WriterT w m) where
  type TxBuilderStrategy (CPS.WriterT w m) = TxBuilderStrategy m
  buildTxBodyWithStrategy x = lift . buildTxBodyWithStrategy x
  buildTxBodyWithStrategyAndExtraConfiguration x ec = lift . buildTxBodyWithStrategyAndExtraConfiguration x ec
  buildTxBodyParallelWithStrategy x = lift . buildTxBodyParallelWithStrategy x
  buildTxBodyChainingWithStrategy x = lift . buildTxBodyChainingWithStrategy x
  buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted = lift . buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted

instance (GYTxMonad m, Monoid w) => GYTxMonad (CPS.WriterT w m) where
  signTxBody = lift . signTxBody
  signTxBodyWithStake = lift . signTxBodyWithStake
  submitTx = lift . submitTx
  awaitTxConfirmed' p = lift . awaitTxConfirmed' p

instance (GYTxBuilderMonad m, Monoid w) => GYTxBuilderMonad (Strict.WriterT w m) where
  type TxBuilderStrategy (Strict.WriterT w m) = TxBuilderStrategy m
  buildTxBodyWithStrategy x = lift . buildTxBodyWithStrategy x
  buildTxBodyWithStrategyAndExtraConfiguration x ec = lift . buildTxBodyWithStrategyAndExtraConfiguration x ec
  buildTxBodyParallelWithStrategy x = lift . buildTxBodyParallelWithStrategy x
  buildTxBodyChainingWithStrategy x = lift . buildTxBodyChainingWithStrategy x
  buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted = lift . buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted

instance (GYTxMonad m, Monoid w) => GYTxMonad (Strict.WriterT w m) where
  signTxBody = lift . signTxBody
  signTxBodyWithStake = lift . signTxBodyWithStake
  submitTx = lift . submitTx
  awaitTxConfirmed' p = lift . awaitTxConfirmed' p

instance (GYTxBuilderMonad m, Monoid w) => GYTxBuilderMonad (Lazy.WriterT w m) where
  type TxBuilderStrategy (Lazy.WriterT w m) = TxBuilderStrategy m
  buildTxBodyWithStrategy x = lift . buildTxBodyWithStrategy x
  buildTxBodyWithStrategyAndExtraConfiguration x ec = lift . buildTxBodyWithStrategyAndExtraConfiguration x ec
  buildTxBodyParallelWithStrategy x = lift . buildTxBodyParallelWithStrategy x
  buildTxBodyChainingWithStrategy x = lift . buildTxBodyChainingWithStrategy x
  buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted = lift . buildSubTxBodyWithStrategyAndExtraConfiguration x ec given wanted

instance (GYTxMonad m, Monoid w) => GYTxMonad (Lazy.WriterT w m) where
  signTxBody = lift . signTxBody
  signTxBodyWithStake = lift . signTxBodyWithStake
  submitTx = lift . submitTx
  awaitTxConfirmed' p = lift . awaitTxConfirmed' p

-- | A version of 'lookupDatum' that raises 'GYNoDatumForHash' if the datum is not found.
lookupDatum' :: GYTxQueryMonad m => GYDatumHash -> m GYDatum
lookupDatum' h = lookupDatum h >>= maybe (throwError . GYQueryDatumException $ GYNoDatumForHash h) pure

-- | A version of 'utxoAtTxOutRef' that raises 'GYNoUtxoAtRef' if the utxo is not found.
utxoAtTxOutRef' :: GYTxQueryMonad m => GYTxOutRef -> m GYUTxO
utxoAtTxOutRef' ref =
  utxoAtTxOutRef ref
    >>= maybe
      (throwError . GYQueryUTxOException $ GYNoUtxoAtRef ref)
      pure

-- | A version of 'utxoAtTxOutRefWithDatum' that raises 'GYNoUtxoAtRef' if the utxo is not found.
utxoAtTxOutRefWithDatum' :: GYTxQueryMonad m => GYTxOutRef -> m (GYUTxO, Maybe GYDatum)
utxoAtTxOutRefWithDatum' ref =
  utxoAtTxOutRefWithDatum ref
    >>= maybe
      (throwError . GYQueryUTxOException $ GYNoUtxoAtRef ref)
      pure

-- | Returns some UTxO present in wallet which doesn't have reference script.
someUTxOWithoutRefScript :: GYTxUserQueryMonad m => m GYTxOutRef
someUTxOWithoutRefScript = do
  utxosToConsider <- utxosRemoveRefScripts <$> availableUTxOs
  addrs <- ownAddresses
  case someTxOutRef utxosToConsider of
    Just (oref, _) -> return oref
    Nothing -> throwError . GYQueryUTxOException $ GYNoUtxosAtAddress addrs -- TODO: Possible to put better error message here?

-------------------------------------------------------------------------------
-- Slot <-> Time conversion functions within the monad
-------------------------------------------------------------------------------

-- | Get the starting 'GYTime' of a 'GYSlot' in 'GYTxMonad'.
slotToBeginTime :: GYTxQueryMonad f => GYSlot -> f GYTime
slotToBeginTime x = flip slotToBeginTimePure x <$> slotConfig

-- | Get the ending 'GYTime' of a 'GYSlot' (inclusive) in 'GYTxMonad'.
slotToEndTime :: GYTxQueryMonad f => GYSlot -> f GYTime
slotToEndTime x = flip slotToEndTimePure x <$> slotConfig

{- | Get the 'GYSlot' of a 'GYTime' in 'GYTxMonad'.

Returns 'Nothing' if given time is before known system start.
-}
enclosingSlotFromTime :: GYTxQueryMonad f => GYTime -> f (Maybe GYSlot)
enclosingSlotFromTime x = flip enclosingSlotFromTimePure x <$> slotConfig

{- | Partial version of 'enclosingSlotFromTime'.

Raises 'GYTimeUnderflowException' if given time is before known system start.
-}
enclosingSlotFromTime' :: GYTxQueryMonad m => GYTime -> m GYSlot
enclosingSlotFromTime' x = do
  sysStart <- gyscSystemStart <$> slotConfig
  enclosingSlotFromTime x >>= maybe (throwError $ GYTimeUnderflowException sysStart x) pure

-- | Get epoch number in which the given slot belongs to.
slotToEpoch :: GYTxQueryMonad m => GYSlot -> m GYEpochNo
slotToEpoch s = flip slotToEpochPure s <$> slotConfig

-- | Get the first slot in the given epoch.
epochToBeginSlot :: GYTxQueryMonad m => GYEpochNo -> m GYSlot
epochToBeginSlot e = flip epochToBeginSlotPure e <$> slotConfig

-------------------------------------------------------------------------------
-- Utilities
-------------------------------------------------------------------------------

-- | Calculate script's address.
scriptAddress :: GYTxQueryMonad m => GYScript v -> m GYAddress
scriptAddress v = do
  nid <- networkId
  return $ addressFromValidator nid v

-- | Calculate script's address.
scriptAddress' :: GYTxQueryMonad m => GYScriptHash -> m GYAddress
scriptAddress' h = do
  nid <- networkId
  return $ addressFromValidatorHash nid h

{- | Convert a 'Plutus.Address' to 'GYAddress' in 'GYTxMonad'.

Explicitly returns an error rather than throwing it.
-}
addressFromPlutusM :: GYTxQueryMonad m => Plutus.Address -> m (Either PlutusToCardanoError GYAddress)
addressFromPlutusM addr = flip addressFromPlutus addr <$> networkId

-- | 'hush'ed version of 'addressFromPlutusM'.
addressFromPlutusHushedM :: GYTxQueryMonad m => Plutus.Address -> m (Maybe GYAddress)
addressFromPlutusHushedM addr = fmap hush $ flip addressFromPlutus addr <$> networkId

{- | Convert a 'Plutus.Address' to 'GYAddress' in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
addressFromPlutus' :: GYTxQueryMonad m => Plutus.Address -> m GYAddress
addressFromPlutus' addr = do
  x <- addressFromPlutusM addr
  liftEither $ first (GYConversionException . GYLedgerToCardanoError) x

{- | Convert 'GYAddress' to 'GYPubKeyHash' in 'GYTxMonad'.

Throw 'GYConversionException' if address is not key-hash one.
-}
addressToPubKeyHash' :: MonadError GYTxMonadException m => GYAddress -> m GYPubKeyHash
addressToPubKeyHash' addr =
  maybe
    (throwError . GYConversionException $ GYNotPubKeyAddress addr)
    pure
    (addressToPubKeyHash addr)

addressToPubKeyHashIO :: GYAddress -> IO GYPubKeyHash
addressToPubKeyHashIO addr =
  maybe
    (throwIO . GYConversionException $ GYNotPubKeyAddress addr)
    pure
    (addressToPubKeyHash addr)

{- | Convert 'GYAddress' to 'GYScriptHash' in 'GYTxMonad'.

Throw 'GYConversionException' if address is not script-hash one.
-}
addressToValidatorHash' :: MonadError GYTxMonadException m => GYAddress -> m GYScriptHash
addressToValidatorHash' addr =
  maybe
    (throwError . GYConversionException $ GYNotPubKeyAddress addr)
    pure
    (addressToValidatorHash addr)

addressToValidatorHashIO :: GYAddress -> IO GYScriptHash
addressToValidatorHashIO addr =
  maybe
    (throwIO . GYConversionException $ GYNotScriptAddress addr)
    pure
    (addressToValidatorHash addr)

{- | Convert a 'Plutus.Value' to 'GYValue' in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
valueFromPlutus' :: MonadError GYTxMonadException m => Plutus.Value -> m GYValue
valueFromPlutus' val =
  either
    (throwError . GYConversionException . flip GYInvalidPlutusValue val)
    pure
    (valueFromPlutus val)

{- | Convert a 'Plutus.Value' to 'GYValue' in 'IO'.

Throw 'GYConversionException' if conversion fails.
-}
valueFromPlutusIO :: Plutus.Value -> IO GYValue
valueFromPlutusIO val =
  either
    (throwIO . GYConversionException . flip GYInvalidPlutusValue val)
    pure
    (valueFromPlutus val)

{- | Create a 'GYAssetClass' from the textual representation of currency symbol and token name in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
makeAssetClass' :: MonadError GYTxMonadException m => Text -> Text -> m GYAssetClass
makeAssetClass' a b =
  either
    (throwError . GYConversionException . GYInvalidAssetClass . Txt.pack)
    pure
    (makeAssetClass a b)

{- | 'makeAssetClass'' in the IO monad.

Throw 'GYConversionException' if conversion fails.
-}
makeAssetClassIO :: Text -> Text -> IO GYAssetClass
makeAssetClassIO a b =
  either
    (throwIO . GYConversionException . GYInvalidAssetClass . Txt.pack)
    pure
    (makeAssetClass a b)

{- | Convert a 'Plutus.AssetClass' to 'GYAssetClass' in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
assetClassFromPlutus' :: MonadError GYTxMonadException m => Plutus.AssetClass -> m GYAssetClass
assetClassFromPlutus' x =
  either
    (throwError . GYConversionException . GYInvalidPlutusAsset)
    pure
    (assetClassFromPlutus x)

{- | Convert a 'PlutusValue.TokenName' to 'GYTokenName' in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
tokenNameFromPlutus' :: MonadError GYTxMonadException m => Plutus.TokenName -> m GYTokenName
tokenNameFromPlutus' x =
  maybe
    (throwError . GYConversionException . GYInvalidPlutusAsset $ GYTokenNameTooBig x)
    pure
    (tokenNameFromPlutus x)

{- | Convert a 'Plutus.TxOutRef' to 'GYTxOutRef' in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
txOutRefFromPlutus' :: MonadError GYTxMonadException m => Plutus.TxOutRef -> m GYTxOutRef
txOutRefFromPlutus' ref =
  either
    (throwError . GYConversionException . GYLedgerToCardanoError)
    pure
    (txOutRefFromPlutus ref)

{- | Convert a 'Plutus.DatumHash' to 'GYDatumHash' in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
datumHashFromPlutus' :: MonadError GYTxMonadException m => Plutus.DatumHash -> m GYDatumHash
datumHashFromPlutus' dh =
  either
    (throwError . GYConversionException . GYLedgerToCardanoError)
    pure
    (datumHashFromPlutus dh)

{- | Convert a 'Plutus.PubKeyHash' to 'GYPubKeyHash' in 'GYTxMonad'.

Throw 'GYConversionException' if conversion fails.
-}
pubKeyHashFromPlutus' :: MonadError GYTxMonadException m => Plutus.PubKeyHash -> m GYPubKeyHash
pubKeyHashFromPlutus' pkh =
  either
    (throwError . GYConversionException . GYLedgerToCardanoError)
    pure
    (pubKeyHashFromPlutus pkh)

{- | Parse the bech32 representation of an address into 'GYAddress' in 'GYTxMonad'.

Throw 'GYConversionException' if parsing fails.
-}
addressFromText' :: MonadError GYTxMonadException m => Text -> m GYAddress
addressFromText' addr =
  maybe
    (throwError . GYConversionException $ GYInvalidAddressText addr)
    pure
    (addressFromTextMaybe addr)

-- | Advance 'GYSlot' forward in 'GYTxMonad'. If slot value overflows, throw 'GYSlotOverflowException'.
advanceSlot' :: MonadError GYTxMonadException m => GYSlot -> Natural -> m GYSlot
advanceSlot' s t =
  maybe
    (throwError $ GYSlotOverflowException s t)
    pure
    (advanceSlot s t)

utxosDatums :: forall m a. (GYTxQueryMonad m, Plutus.FromData a) => GYUTxOs -> m (Map GYTxOutRef (GYAddress, GYValue, a))
utxosDatums = witherUTxOs utxoDatumHushed

-- | Pure variant of `utxosDatums`.
utxosDatumsPure :: Plutus.FromData a => [(GYUTxO, Maybe GYDatum)] -> Map GYTxOutRef (GYAddress, GYValue, a)
utxosDatumsPure = Map.fromList . mapMaybe utxoDatumPureHushed

-- | Like `utxosDatumsPure` but also returns original raw `GYDatum`.
utxosDatumsPureWithOriginalDatum :: Plutus.FromData a => [(GYUTxO, Maybe GYDatum)] -> Map GYTxOutRef (GYAddress, GYValue, a, GYDatum)
utxosDatumsPureWithOriginalDatum = Map.fromList . mapMaybe utxoDatumPureHushedWithOriginalDatum

utxoDatum :: (GYTxQueryMonad m, Plutus.FromData a) => GYUTxO -> m (Either GYQueryDatumError (GYAddress, GYValue, a))
utxoDatum utxo = case utxoOutDatum utxo of
  GYOutDatumNone -> pure . Left $ GYNoDatumHash utxo
  GYOutDatumHash h -> do
    md <- lookupDatum h
    case md of
      Nothing -> pure . Left $ GYNoDatumForHash h
      Just d -> datumToRes d
  GYOutDatumInline d -> datumToRes d
 where
  datumToRes x = case Plutus.fromBuiltinData $ datumToPlutus' x of
    Nothing -> pure . Left $ GYInvalidDatum x
    Just a -> pure $ Right (utxoAddress utxo, utxoValue utxo, a)

-- | Obtain original datum representation of an UTxO.
utxoDatumPureHushed :: Plutus.FromData a => (GYUTxO, Maybe GYDatum) -> Maybe (GYTxOutRef, (GYAddress, GYValue, a))
utxoDatumPureHushed (_utxo, Nothing) = Nothing
utxoDatumPureHushed (GYUTxO {..}, Just d) =
  datumToPlutus' d & Plutus.fromBuiltinData <&> \d' -> (utxoRef, (utxoAddress, utxoValue, d'))

-- | Like `utxoDatumPureHushed` but also returns original raw `GYDatum`.
utxoDatumPureHushedWithOriginalDatum :: Plutus.FromData a => (GYUTxO, Maybe GYDatum) -> Maybe (GYTxOutRef, (GYAddress, GYValue, a, GYDatum))
utxoDatumPureHushedWithOriginalDatum (_utxo, Nothing) = Nothing
utxoDatumPureHushedWithOriginalDatum (GYUTxO {..}, Just d) =
  datumToPlutus' d & Plutus.fromBuiltinData <&> \d' -> (utxoRef, (utxoAddress, utxoValue, d', d))

-- | Pure variant of `utxoDatum`.
utxoDatumPure :: Plutus.FromData a => (GYUTxO, Maybe GYDatum) -> Either GYQueryDatumError (GYAddress, GYValue, a)
utxoDatumPure (utxo, Nothing) = Left $ GYNoDatumHash utxo
utxoDatumPure (GYUTxO {..}, Just d) =
  case Plutus.fromBuiltinData $ datumToPlutus' d of
    Nothing -> Left $ GYInvalidDatum d
    Just a -> Right (utxoAddress, utxoValue, a)

-- | Like `utxoDatumPure` but also returns original raw datum.
utxoDatumPureWithOriginalDatum :: Plutus.FromData a => (GYUTxO, Maybe GYDatum) -> Either GYQueryDatumError (GYAddress, GYValue, a, GYDatum)
utxoDatumPureWithOriginalDatum (utxo, Nothing) = Left $ GYNoDatumHash utxo
utxoDatumPureWithOriginalDatum (GYUTxO {..}, Just d) =
  case Plutus.fromBuiltinData $ datumToPlutus' d of
    Nothing -> Left $ GYInvalidDatum d
    Just a -> Right (utxoAddress, utxoValue, a, d)

-- | Version of 'utxoDatum' that throws 'GYTxMonadException'.
utxoDatum' :: (GYTxQueryMonad m, Plutus.FromData a) => GYUTxO -> m (GYAddress, GYValue, a)
utxoDatum' utxo = do
  x <- utxoDatum utxo
  liftEither $ first GYQueryDatumException x

-- | Version of 'utxoDatumPure' that throws 'GYTxMonadException'.
utxoDatumPure' :: (MonadError GYTxMonadException m, Plutus.FromData a) => (GYUTxO, Maybe GYDatum) -> m (GYAddress, GYValue, a)
utxoDatumPure' utxoWithDatum = do
  let x = utxoDatumPure utxoWithDatum
  liftEither $ first GYQueryDatumException x

-- | Like `utxoDatumPure'` but also returns original raw datum.
utxoDatumPureWithOriginalDatum' :: (MonadError GYTxMonadException m, Plutus.FromData a) => (GYUTxO, Maybe GYDatum) -> m (GYAddress, GYValue, a, GYDatum)
utxoDatumPureWithOriginalDatum' utxoWithDatum = do
  let x = utxoDatumPureWithOriginalDatum utxoWithDatum
  liftEither $ first GYQueryDatumException x

utxoDatumHushed :: (GYTxQueryMonad m, Plutus.FromData a) => GYUTxO -> m (Maybe (GYAddress, GYValue, a))
utxoDatumHushed = fmap hush . utxoDatum

mustHaveInput :: GYTxIn v -> GYTxSkeleton v
mustHaveInput i = emptyGYTxSkeleton {gytxIns = [i]}

mustHaveRefInput :: GYTxOutRef -> GYTxSkeleton v
mustHaveRefInput i = emptyGYTxSkeleton {gytxRefIns = GYTxSkeletonRefIns (Set.singleton i)}

mustHaveOutput :: GYTxOut v -> GYTxSkeleton v
mustHaveOutput o = emptyGYTxSkeleton {gytxOuts = [o]}

mustHaveOptionalOutput :: Maybe (GYTxOut v) -> GYTxSkeleton v
mustHaveOptionalOutput = maybe mempty $ \o -> emptyGYTxSkeleton {gytxOuts = [o]}

mustHaveTxMetadata :: Maybe GYTxMetadata -> GYTxSkeleton v
mustHaveTxMetadata m = emptyGYTxSkeleton {gytxMetadata = m}

mustHaveVotingProcedures :: VersionIsGreaterOrEqual v 'PlutusV3 => GYTxVotingProcedures v -> GYTxSkeleton v
mustHaveVotingProcedures vp = emptyGYTxSkeleton {gytxVotingProcedures = GYTxSkeletonVotingProcedures vp}

mustHaveProposalProcedure :: VersionIsGreaterOrEqual v 'PlutusV3 => GYProposalProcedurePB -> GYTxBuildWitness v -> GYTxSkeleton v
mustHaveProposalProcedure pp w = mustHaveProposalProcedures [(pp, w)]

mustHaveProposalProcedures :: VersionIsGreaterOrEqual v 'PlutusV3 => [(GYProposalProcedurePB, GYTxBuildWitness v)] -> GYTxSkeleton v
mustHaveProposalProcedures pps = emptyGYTxSkeleton {gytxProposalProcedures = GYTxSkeletonProposalProcedures pps}

{- | The script must approve the transaction, although it neither spends nor mints anything. The redeemer is not used for a simple script. A script is a guard once: if it is given twice, the first redeemer counts.

Needs the Dijkstra format, see 'GeniusYield.Transaction.Common.gytxecEra'. In that format, 'mustBeSignedBy' makes a key a guard.
-}
mustBeGuardedBy :: VersionIsGreaterOrEqual v 'PlutusV4 => GYBuildScript v -> GYRedeemer -> GYTxSkeleton v
mustBeGuardedBy script redeemer = mustHaveDijkstraFeatures mempty {gytxdfGuards = [(script, redeemer)]}

-- | Puts lovelace into the account of a stake address, which must be registered, at the latest by this transaction. Needs the Dijkstra format, see 'GeniusYield.Transaction.Common.gytxecEra'.
mustHaveDirectDeposit :: VersionIsGreaterOrEqual v 'PlutusV4 => GYStakeAddress -> Natural -> GYTxSkeleton v
mustHaveDirectDeposit _ 0 = mempty
mustHaveDirectDeposit addr amount = mustHaveDijkstraFeatures mempty {gytxdfDirectDeposits = Map.singleton addr amount}

{- | The network only accepts the transaction if the account of the stake address holds an amount in this range, before the withdrawals, certificates and deposits of the transaction. The stake address must be registered already, whatever the range.

Needs the Dijkstra format, see 'GeniusYield.Transaction.Common.gytxecEra'.
-}
mustHaveAccountBalance :: VersionIsGreaterOrEqual v 'PlutusV4 => GYStakeAddress -> GYAccountBalanceRange -> GYTxSkeleton v
mustHaveAccountBalance addr range = mustHaveDijkstraFeatures mempty {gytxdfAccountBalances = Map.singleton addr range}

-- | Like 'mustHaveAccountBalance', but before the inner transactions as well. An inner transaction can not have this.
mustHaveStartingAccountBalance :: VersionIsGreaterOrEqual v 'PlutusV4 => GYStakeAddress -> GYAccountBalanceRange -> GYTxSkeleton v
mustHaveStartingAccountBalance addr range = mustHaveDijkstraFeatures mempty {gytxdfStartingAccountBalances = Map.singleton addr range}

{- | Carries another transaction, whose owner has signed it already: the network accepts both or none, see [CIP-0118](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0118). The builder adds what the other transaction lacks and takes what it leaves over. The inner transactions run in the order of the skeleton, before this one.

__You pay whatever the inner transaction lacks__, without a warning, and the fee for its size, its scripts and their budgets. If it comes from someone else, look at 'subTxBalance' and at 'txBodyFee' after you build and before you sign. A look before you build is not enough: when a pool retires in between, an inner transaction that registers it lacks the deposit all of a sudden.

If the same inner transaction is there twice, it is carried once, with the signatures of both. So look at a copy from someone else before you combine it with yours: a wrong signature makes the whole bundle invalid. Its witnesses lose the scripts that another part of the bundle carries. This does not change what its owner signed.

This transaction must also have the guards that the inner one asks for, see 'subTxTopLevelGuards'. Add a key with 'mustBeSignedBy' and a script with 'mustBeGuardedBy'.

If this transaction runs a Plutus V1 to V3 script, it must balance on its own, and so must the inner transactions together.

Needs the Dijkstra format, see 'GeniusYield.Transaction.Common.gytxecEra'.
-}
mustHaveSubTx :: GYSubTx -> GYTxSkeleton v
mustHaveSubTx tx = emptyGYTxSkeleton {gytxSubTxs = [tx]}

{- | The outermost transaction must have this guard. An inner transaction uses this to control who can carry it, because only a guard of the outermost transaction sees the whole bundle.

Needs the Dijkstra format, see 'GeniusYield.Transaction.Common.gytxecEra'.
-}
mustHaveTopLevelGuard :: VersionIsGreaterOrEqual v 'PlutusV4 => GYTopLevelGuard -> GYTxSkeleton v
mustHaveTopLevelGuard guard' = mustHaveDijkstraFeatures mempty {gytxdfTopLevelGuards = [guard']}

mustHaveDijkstraFeatures :: VersionIsGreaterOrEqual v 'PlutusV4 => GYTxDijkstraFeatures v -> GYTxSkeleton v
mustHaveDijkstraFeatures features = emptyGYTxSkeleton {gytxDijkstraFeatures = GYTxSkeletonDijkstraFeatures features}

mustMint :: GYBuildScript v -> GYRedeemer -> GYTokenName -> Integer -> GYTxSkeleton v
mustMint _ _ _ 0 = mempty
mustMint p r tn n = emptyGYTxSkeleton {gytxMint = Map.singleton p (Map.singleton tn n, r)}

mustHaveWithdrawal :: GYTxWdrl v -> GYTxSkeleton v
mustHaveWithdrawal w = mempty {gytxWdrls = [w]}

mustHaveCertificate :: GYTxCert v -> GYTxSkeleton v
mustHaveCertificate c = mempty {gytxCerts = [c]}

mustBeSignedBy :: CanSignTx a => a -> GYTxSkeleton v
mustBeSignedBy pkh = emptyGYTxSkeleton {gytxSigs = Set.singleton $ toPubKeyHash pkh}

isInvalidBefore :: GYSlot -> GYTxSkeleton v
isInvalidBefore s = emptyGYTxSkeleton {gytxInvalidBefore = Just s}

isInvalidAfter :: GYSlot -> GYTxSkeleton v
isInvalidAfter s = emptyGYTxSkeleton {gytxInvalidAfter = Just s}

mustHaveDonation :: VersionIsGreaterOrEqual v 'PlutusV3 => Natural -> GYTxSkeleton v
mustHaveDonation n = emptyGYTxSkeleton {gytxDonation = GYTxSkeletonDonation n}

gyLogDebug', gyLogInfo', gyLogWarning', gyLogError' :: (GYTxQueryMonad m, HasCallStack) => GYLogNamespace -> String -> m ()
gyLogDebug' ns = withFrozenCallStack $ logMsg ns GYDebug
gyLogInfo' ns = withFrozenCallStack $ logMsg ns GYInfo
gyLogWarning' ns = withFrozenCallStack $ logMsg ns GYWarning
gyLogError' ns = withFrozenCallStack $ logMsg ns GYError

-- | Given a skeleton, returns a list of reference to reference script UTxOs which are present as witness.
skeletonToRefScriptsORefs :: GYTxSkeleton v -> [GYTxOutRef]
skeletonToRefScriptsORefs GYTxSkeleton {gytxIns} = go gytxIns []
 where
  go :: [GYTxIn v] -> [GYTxOutRef] -> [GYTxOutRef]
  go [] acc = acc
  go (gytxIn : rest) acc = case gyTxInWitness gytxIn of
    GYTxInWitnessScript gyInScript _ _ -> case gyInScript of
      GYBuildPlutusScriptReference oRef _ -> go rest (oRef : acc)
      _anyOtherMatch -> go rest acc
    _anyOtherMatch -> go rest acc

-- | Log the time a particular monad action took.
wrapReqWithTimeLog :: (GYTxQueryMonad m, MonadIO m) => String -> m a -> m a
wrapReqWithTimeLog label m = do
  start <- liftIO getCurrentTime
  a <- m
  end <- liftIO getCurrentTime
  let dur = end `diffUTCTime` start
  logMsg mempty GYDebug $ label <> " took " <> show dur
  pure a

-- | Synonym of 'wrapReqWithTimeLog'.
wt :: (GYTxQueryMonad m, MonadIO m) => String -> m a -> m a
wt = wrapReqWithTimeLog

{- | The most basic version of 'GYTxSkeleton' builder.

== NOTE ==
This is not meant to be called multiple times with several 'GYTxSkeleton's. As the balancer
will end up using the same utxos across the different txs.

Consider using 'buildTxBodyParallel' or 'buildTxBodyChaining' instead.
-}
buildTxBodyWithStrategy' ::
  forall v m.
  (GYTxSpecialQueryMonad m, GYTxUserQueryMonad m, MonadRandom m) =>
  GYCoinSelectionStrategy ->
  GYTxSkeleton v ->
  m GYTxBody
buildTxBodyWithStrategy' cstrat = buildTxBodyWithStrategyAndExtraConfiguration' cstrat def

buildTxBodyWithStrategyAndExtraConfiguration' ::
  forall v m.
  (GYTxSpecialQueryMonad m, GYTxUserQueryMonad m, MonadRandom m) =>
  GYCoinSelectionStrategy ->
  GYTxExtraConfiguration v ->
  GYTxSkeleton v ->
  m GYTxBody
buildTxBodyWithStrategyAndExtraConfiguration' cstrat ec m = do
  x <- buildTxBodyCore (const id) cstrat ec [m]
  case x of
    GYTxBuildSuccess ne -> pure $ NE.head ne
    GYTxBuildPartialSuccess be _ -> throwError . GYBuildTxException $ GYBuildTxBalancingError be
    GYTxBuildFailure be -> throwError . GYBuildTxException $ GYBuildTxBalancingError be
    -- We know there is precisely one input.
    GYTxBuildNoInputs -> error "buildTxBodyWithStrategyAndExtraConfiguration': absurd"

{- | A multi 'GYTxSkeleton' builder.

This does not perform chaining, i.e does not use utxos created by one of the given transactions in the next one.
However, it does ensure that the balancer does not end up using the same own utxos when building multiple
transactions at once.

This supports failure recovery by utilizing 'GYTxBuildResult'.
-}
buildTxBodyParallelWithStrategy' ::
  (GYTxSpecialQueryMonad m, GYTxUserQueryMonad m, MonadRandom m) =>
  GYCoinSelectionStrategy ->
  [GYTxSkeleton v] ->
  m GYTxBuildResult
buildTxBodyParallelWithStrategy' cstrat m = do
  buildTxBodyCore updateOwnUtxosParallel cstrat def m

{- | A chaining 'GYTxSkeleton' builder.

This will perform chaining, i.e it will use utxos created by one of the given transactions, when building the next one.

This supports failure recovery by utilizing 'GYTxBuildResult'.

**EXPERIMENTAL**
-}
buildTxBodyChainingWithStrategy' ::
  (GYTxSpecialQueryMonad m, GYTxUserQueryMonad m, MonadRandom m) =>
  GYCoinSelectionStrategy ->
  [GYTxSkeleton v] ->
  m GYTxBuildResult
buildTxBodyChainingWithStrategy' cstrat m = do
  addrs <- ownAddresses
  buildTxBodyCore (updateOwnUtxosChaining $ Set.fromList addrs) cstrat def m

{- | The core implementation of buildTxBody: Building 'GYTxBody's out of one or more 'GYTxSkeleton's.

Peculiarly, this is parameterized on:

- An "own utxo update" function, this is meant to govern how the set of known "own utxos" is updated after building a transaction skeleton.

  If the user chooses not to update this set, based on the newly created 'GYTxBody', the same own utxos set will be used for the next
  transaction in the list (if any). Which may lead to the balancer choosing the same utxo inputs again - resulting in a transaction
  conflict.

See 'buildTxBodyF' for an example which _does not update_ used up own utxos for multi 'GYTxSkeleton' builds.

See 'buildTxBodyParallel' for an example which  _removes_ used up own utxos for next 'GYTxSkeleton's (if any).

See 'buildTxBodyChaining' for an example which _removes_ used up own utxos, **and** _adds_ newly created utxos addressed to
own wallet, for next 'GYTxSkeleton's (if any).

The function recovers successfully built tx skeletons, in case the list contains several of them. See: 'GYTxBuildResult'.
-}
buildTxBodyCore ::
  forall v m.
  (GYTxSpecialQueryMonad m, GYTxUserQueryMonad m, MonadRandom m) =>
  -- | Function governing how to update UTxO set when building for multiple skeletons.
  (GYTxBody -> GYUTxOs -> GYUTxOs) ->
  -- | Coin selection strategy.
  GYCoinSelectionStrategy ->
  GYTxExtraConfiguration v ->
  -- | Skeleton(s).
  [GYTxSkeleton v] ->
  m GYTxBuildResult
buildTxBodyCore ownUtxoUpdateF cstrat ec skeletons = do
  logSkeletons skeletons

  -- Obtain constant parameters to be used across several 'GYTxBody' generations.
  ss <- systemStart
  eh <- eraHistory
  pp <- protocolParams
  ps <- poolsFor skeletons
  collateral <- ownCollateral
  addrs <- ownAddresses
  change <- ownChangeAddress

  e <- buildTxCore ss eh pp ps cstrat ownUtxoUpdateF addrs change collateral ec skeletons
  case e of
    Left err -> throwError $ GYBuildTxException err
    Right res -> pure res
 where
  logSkeletons :: [GYTxSkeleton v] -> m ()
  logSkeletons = mapM_ (logMsg "buildTxBody" GYDebug . show)

-- | The registered stake pools that matter for the deposits of the skeletons.
poolsFor :: GYTxSpecialQueryMonad m => [GYTxSkeleton v] -> m (Set (CApi.Hash CApi.StakePoolKey))
poolsFor skeletons
  | any registersPool skeletons = stakePools
  | otherwise =
      -- We just add for retiring pools.
      pure $ foldl' (\acc (GYTxCert pb _) -> case pb of GYStakePoolRetirementCertificatePB spid _ -> Set.insert (stakePoolIdToApi spid) acc; _anyOther -> acc) Set.empty $ concatMap gytxCerts skeletons
 where
  registersPool skeleton =
    any (\(GYTxCert pb _) -> case pb of GYStakePoolRegistrationCertificatePB _ -> True; _anyOther -> False) (gytxCerts skeleton)
      || not (all (null . subTxRegisteredPools) $ gytxSubTxs skeleton)

{- | What an inner transaction leaves over for the others of its bundle. Negative amounts are what it lacks, and gets from them. This includes deposits, refunds, withdrawals, donations and minted tokens.

Whoever carries the transaction pays what it lacks, so check this after you build and before you sign, see 'mustHaveSubTx'.
-}
subTxBalance :: GYTxSpecialQueryMonad m => GYSubTx -> m GYValue
subTxBalance tx = do
  pp <- maybe (throwError $ GYBuildTxException GYBuildTxDijkstraParametersMissing) pure . protocolParametersInEra Exp.DijkstraEra =<< protocolParams
  pools <- poolsFor [mustHaveSubTx tx]
  utxos <- utxosAtTxOutRefs $ subTxTxIns tx
  forM_ (subTxTxIns tx) $ \ref -> when (isNothing $ utxosLookup ref utxos) $ throwError $ GYQueryUTxOException $ GYNoUtxoAtRef ref
  utxosApi <- maybe (throwError $ GYBuildTxException GYBuildTxPlutusV4NotSupported) pure $ utxosToExp @Exp.DijkstraEra utxos
  let Exp.SignedSubTx ltx = subTxToApi tx
  pure $ subTxsBalance pp pools utxosApi [ltx]

-- | The default implementation of 'buildSubTxBodyWithStrategyAndExtraConfiguration'.
buildSubTxBodyWithStrategyAndExtraConfiguration' ::
  (GYTxSpecialQueryMonad m, GYTxUserQueryMonad m, MonadRandom m) =>
  GYCoinSelectionStrategy ->
  GYTxExtraConfiguration v ->
  GYValue ->
  GYValue ->
  GYTxSkeleton v ->
  m GYSubTxBody
buildSubTxBodyWithStrategyAndExtraConfiguration' cstrat ec given wanted skeleton = do
  ss <- systemStart
  eh <- eraHistory
  pp <- protocolParams
  ps <- poolsFor [skeleton]
  collateral <- ownCollateral
  addrs <- ownAddresses
  change <- ownChangeAddress
  buildSubTxCore ss eh pp ps cstrat addrs change collateral ec given wanted skeleton >>= either (throwError . GYBuildTxException) pure

-- | Update own utxo set by removing any utxos used up in the given tx.
updateOwnUtxosParallel :: GYTxBody -> GYUTxOs -> GYUTxOs
updateOwnUtxosParallel txBody = utxosRemoveTxOutRefs (Set.fromList txIns)
 where
  txIns = txBodyAllTxIns txBody

{- | Update own utxo set by removing any utxos used up in the given tx,
**and** adding newly created utxos addressed to own wallet.
-}
updateOwnUtxosChaining :: Set GYAddress -> GYTxBody -> GYUTxOs -> GYUTxOs
updateOwnUtxosChaining ownAddrs txBody utxos = utxosRemoveTxOutRefs (Set.fromList txIns) utxos <> txOutsOwn
 where
  txIns = txBodyAllTxIns txBody
  txOuts = txBodyAllUTxOs txBody
  txOutsOwn = filterUTxOs (\GYUTxO {utxoAddress} -> utxoAddress `Set.member` ownAddrs) txOuts

-- | The content of a transaction body, in the format of the Conway or the Dijkstra era.
data GYTxBodyContent = forall era. Exp.IsEra era => GYTxBodyContent !(Exp.Era era) !(Exp.TxBodyContent (LedgerEra era))

-- | See 'obtainTxBodyContentBuildTx'' for details.
obtainTxBodyContentBuildTx :: forall m. GYTxSpecialQueryMonad m => GYTxBody -> m GYTxBodyContent
obtainTxBodyContentBuildTx txBody = fst <$> obtainTxBodyContentBuildTx' txBody

{- | Obtain the content that builds the given 'GYTxBody'. Also returns the set of UTxOs used as input in this transaction (reference and spending inputs).

__CAUTION__: This does not account for voting procedures and proposal procedures present inside the original transaction, nor for its network id.

Throws 'GYUnsupportedTxBodyContent' if the transaction has Plutus scripts in its auxiliary data. Inner transactions are kept as they are, because they are signed. The UTxOs returned include their inputs and reference inputs. If you change the content, calculate the fee again: it also pays for the inner transactions.
A transaction that runs a script which only its own outputs carry throws 'GYNoScriptForHash'.
-}
obtainTxBodyContentBuildTx' :: forall m. GYTxSpecialQueryMonad m => GYTxBody -> m (GYTxBodyContent, GYUTxOs)
obtainTxBodyContentBuildTx' body = case unsignedTx body of
  GYTx era (CApi.ShelleyTx _ ltx) -> do
    pp <- maybe (throwError $ GYBuildTxException GYBuildTxDijkstraParametersMissing) pure . protocolParametersInEra era =<< protocolParams
    first (GYTxBodyContent era) <$> rebuildTxBodyContent era pp (txBodySubTxs body) (Exp.obtainCommonConstraints era $ Exp.UnsignedTx ltx)

rebuildTxBodyContent ::
  forall era m.
  (Exp.IsEra era, GYTxSpecialQueryMonad m) =>
  Exp.Era era ->
  Ledger.PParams (LedgerEra era) ->
  -- | Its inner transactions.
  [GYSubTx] ->
  Exp.UnsignedTx (LedgerEra era) ->
  m (Exp.TxBodyContent (LedgerEra era), GYUTxOs)
rebuildTxBodyContent era pp subTxs tx@(Exp.UnsignedTx ltx) = Exp.obtainCommonConstraints era $ do
  let Exp.TxView {tvBody = Exp.BodyView {..}, tvWitnesses = Exp.TxWitnessesView {..}} = Exp.viewUnsignedTx era tx
      Exp.TopTxView {..} = bvTopTxOnlyFields
      spendRefs = map txOutRefFromApi bvIns
      refRefs = map txOutRefFromApi bvInsReference
      noUtxoAt = throwError . GYQueryUTxOException . GYNoUtxoAtRef
      unsupported = throwError . GYObtainTxBodyContentException . GYUnsupportedTxBodyContent

  unless (null bvAuxPlutusScripts) $ unsupported "Plutus scripts in the auxiliary data"

  -- Redeemers point to inputs by their position in the transaction, so none may be missing and the provider's order does not count.
  spendUtxos <- utxosAtTxOutRefsWithDatums spendRefs
  let spendUtxosByRef = Map.fromList [(utxoRef utxo, found) | found@(utxo, _) <- spendUtxos]
  resolvedSpendIns <- forM spendRefs $ \ref -> maybe (noUtxoAt ref) pure $ Map.lookup ref spendUtxosByRef
  let otherRefs = refRefs <> concat [subTxTxIns subTx <> subTxTxInsReference subTx | subTx <- subTxs]
  otherUtxos <- utxosAtTxOutRefs otherRefs
  forM_ otherRefs $ \ref -> when (isNothing $ utxosLookup ref otherUtxos) $ noUtxoAt ref

  let totalIns = otherUtxos <> utxosFromList (map fst resolvedSpendIns)
      -- Scripts are shared between all transactions of a bundle.
      refScripts = Map.fromList [(hashAnyScript s, (Just utxoRef, s)) | GYUTxO {utxoRef, utxoRefScript = Just s} <- utxosToList totalIns]
      witnessScripts =
        Map.fromList
          [ (hashAnyScript s', (Nothing, s'))
          | s <- Map.elems (ltx ^. Ledger.witsTxL . Ledger.scriptTxWitsL) <> subTxScripts
          , Just s' <- [someScriptFromReferenceApi $ CApi.scriptInEraToRefScript $ CApi.fromShelleyBasedScript (CApi.convert era) s]
          ]
      subTxScripts = case era of
        Exp.ConwayEra -> []
        Exp.DijkstraEra -> concat [Map.elems $ subTx ^. Ledger.witsTxL . Ledger.scriptTxWitsL | Exp.SignedSubTx subTx <- subTxToApi <$> subTxs]
      scripts = refScripts <> witnessScripts
      redeemers = Map.fromList [(redeemerIndex trvPurpose trvIndex, (redeemerFromApi trvData, trvExUnits)) | Exp.TxRedeemerView {..} <- twvRedeemers]

      redeemerFor ix = maybe (throwError $ GYObtainTxBodyContentException $ GYNoRedeemerForPurpose ix) (pure . fst) $ Map.lookup ix redeemers

      scriptFor sh = maybe (throwError $ GYObtainTxBodyContentException $ GYNoScriptForHash sh) (pure . uncurry buildScript) $ Map.lookup sh scripts

      -- Simple scripts have no redeemer, so it is looked up for Plutus scripts only.
      witnessFor :: GYCredential kr -> CApi.ScriptWitnessIndex -> m (GYTxBuildWitness 'PlutusV1)
      witnessFor cred ix = case cred of
        GYCredentialByKey _ -> pure GYTxBuildWitnessKey
        GYCredentialByScript sh ->
          scriptFor sh >>= \case
            GYBuildSimpleScript s -> pure $ GYTxBuildWitnessSimpleScript s
            GYBuildPlutusScript s -> GYTxBuildWitnessPlutusScript s <$> redeemerFor ix

      -- The era of the transaction supports its own scripts.
      supported :: Maybe a -> m a
      supported = maybe (throwError $ GYBuildTxException GYBuildTxPlutusV4NotSupported) pure

  ins <- forM (zip [0 ..] resolvedSpendIns) $ \(ix, (utxo, mdatum)) -> do
    witness <- maybe (pure GYTxBuildWitnessKey) (`witnessFor` CApi.ScriptWitnessIndexTxIn ix) $ addressToPaymentCredential $ utxoAddress utxo
    supported $
      txInToExp @era (isInlineDatum $ utxoOutDatum utxo) $
        GYTxIn (utxoRef utxo) $ case witness of
          GYTxBuildWitnessKey -> GYTxInWitnessKey
          GYTxBuildWitnessSimpleScript s -> GYTxInWitnessSimpleScript s
          GYTxBuildWitnessPlutusScript s redeemer -> GYTxInWitnessScript s mdatum redeemer
  withdrawals <- forM (zip [0 ..] bvWithdrawals) $ \(ix, (stakeAddress, amount)) -> do
    witness <- witnessFor (stakeAddressToCredential $ stakeAddressFromApi stakeAddress) $ CApi.ScriptWitnessIndexWithdrawal ix
    (stakeAddress,amount,) <$> supported (withdrawalWitnessToExp @era witness)
  certificates <- forM (zip [0 ..] bvCertificates) $ \(ix, cert) -> do
    cred <- maybe (throwError $ GYObtainTxBodyContentException $ GYInvalidCertificate cert) (pure . certificateToStakeCredential) $ certificateFromApiMaybe cert
    witness <- witnessFor cred $ CApi.ScriptWitnessIndexCertificate ix
    (cert,) <$> supported (certificateWitnessToExp @era witness)
  mints <- forM (zip [0 ..] $ Map.toAscList bvMintValue) $ \(ix, (policy, assets)) -> do
    script <- scriptFor $ scriptHashFromApi $ CApi.unPolicyId policy
    redeemer <- case script of
      GYBuildSimpleScript _ -> pure unitRedeemer
      GYBuildPlutusScript _ -> redeemerFor $ CApi.ScriptWitnessIndexMint ix
    (policy,) . (assets,) <$> supported (mintingWitnessToExp @era script redeemer)

  -- Key guards need no witness, but they count for the positions that redeemers point to.
  guardEntries <- forM (zip [0 ..] bvGuards) $ \(ix, cred) -> case cred of
    Ledger.KeyHashObj _ -> pure (cred, Nothing)
    Ledger.ScriptHashObj sh -> do
      script <- scriptFor $ scriptHashFromLedger sh
      redeemer <- case script of
        GYBuildSimpleScript _ -> pure unitRedeemer
        GYBuildPlutusScript _ -> redeemerFor $ CApi.ScriptWitnessIndexGuarding ix
      (cred,) . Just <$> supported (guardWitnessToExp @era script redeemer)
  guards <- either (unsupported . Txt.pack . show) pure $ Exp.mkTxGuards guardEntries

  let
    -- Datums that the transaction may have without spending an input that needs them.
    outDatumHashes =
      Set.fromList $
        [h | Exp.TxOut out <- bvOuts, Ledger.DatumHash h <- [out ^. Ledger.datumTxOutL]]
          <> [ h'
             | GYUTxO {utxoOutDatum = GYOutDatumHash h} <- mapMaybe (`utxosLookup` otherUtxos) (refRefs <> concatMap subTxTxInsReference subTxs) <> concatMap (utxosToList . subTxUTxOs) subTxs
             , let CApi.ScriptDataHash h' = datumHashToApi h
             ]
    content =
      Exp.defaultTxBodyContent
        & Exp.setTxIns ins
        & Exp.setTxInsCollateral ttvInsCollateral
        & Exp.setTxInsReference (Exp.TxInsReference bvInsReference Set.empty)
        & Exp.setTxOuts bvOuts
        & Exp.setTxSupplementalDatums (Map.restrictKeys twvDatums outDatumHashes)
        & maybe id Exp.setTxTotalCollateral ttvTotalCollateral
        & maybe id (\(Exp.TxOut out) -> Exp.setTxReturnCollateral $ Exp.TxReturnCollateral out) ttvReturnCollateral
        & Exp.setTxFee ttvFee
        & maybe id Exp.setTxValidityLowerBound bvValidityLowerBound
        & maybe id Exp.setTxValidityUpperBound bvValidityUpperBound
        & Exp.setTxMetadata bvMetadata
        & Exp.setTxAuxScripts bvAuxScripts
        & Exp.setTxExtraKeyWits ttvExtraKeyWits
        & Exp.setTxGuards guards
        & Exp.setTxDirectDeposits bvDirectDeposits
        & Exp.setTxAccountBalanceIntervals bvAccountBalanceIntervals
        & Exp.setTxRequiredTopLevelGuards bvRequiredTopLevelGuards
        & Exp.setTxStartingAccountBalanceIntervals ttvStartingAccountBalanceIntervals
        & (case era of Exp.ConwayEra -> id; Exp.DijkstraEra -> Exp.setTxSignedSubTransactions (subTxToApi <$> subTxs))
        & Exp.setTxProtocolParams pp
        & Exp.setTxWithdrawals (Exp.TxWithdrawals withdrawals)
        & Exp.setTxCertificates (Exp.mkTxCertificates era certificates)
        & Exp.setTxMintValue (Exp.TxMintValue $ Map.fromList mints)
        & Exp.setTxScriptValidity ttvScriptValidity
        & maybe id Exp.setTxCurrentTreasuryValue bvCurrentTreasuryValue
        & (if bvTreasuryDonation == 0 then id else Exp.setTxTreasuryDonation bvTreasuryDonation)
  content' <- either (throwError . GYBuildTxException . GYBuildTxBodyErrorAutoBalance) pure $ Exp.substituteExecutionUnits (Map.map snd redeemers) content
  pure (content', totalIns)
 where
  redeemerIndex = \case
    Exp.SpendingScript -> CApi.ScriptWitnessIndexTxIn
    Exp.MintingScript -> CApi.ScriptWitnessIndexMint
    Exp.WithdrawingScript -> CApi.ScriptWitnessIndexWithdrawal
    Exp.CertifyingScript -> CApi.ScriptWitnessIndexCertificate
    Exp.ProposingScript -> CApi.ScriptWitnessIndexProposing
    Exp.VotingScript -> CApi.ScriptWitnessIndexVoting
    Exp.GuardingScript -> CApi.ScriptWitnessIndexGuarding

  buildScript :: Maybe GYTxOutRef -> GYAnyScript -> GYBuildScript 'PlutusV1
  buildScript mref = \case
    GYSimpleScript s -> GYBuildSimpleScript $ maybe GYBuildSimpleScriptInlined GYBuildSimpleScriptReference mref s
    GYPlutusScript s -> GYBuildPlutusScript $ case scriptVersion s of
      SingPlutusV1 -> plutus s
      SingPlutusV2 -> plutus s
      SingPlutusV3 -> plutus s
      SingPlutusV4 -> plutus s
   where
    plutus :: v `VersionIsGreaterOrEqual` 'PlutusV1 => GYScript v -> GYBuildPlutusScript 'PlutusV1
    plutus = maybe GYBuildPlutusScriptInlined GYBuildPlutusScriptReference mref
