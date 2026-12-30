{- |
Module      : GeniusYield.Transaction.Common
Description : Common utility types used during transaction building and coin selection.
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Transaction.Common (
  GYBalancedTx (..),
  GYTxDijkstraFeatures (..),
  uniqueGuards,
  GYTxInDetailed (..),
  utxoFromTxInDetailed,
  utxoToTxInDetailed,
  GYTxExtraConfiguration (..),
  GYBuildTxError (..),
  GYBalancingError (..),
  minimumUTxO,
  minimumApiUTxO,
  minimumGYUTxO,
  refScriptFee,
  adjustTxOut,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger (unNonZero, unboundRational)
import Cardano.Ledger.Coin qualified as Ledger
import Cardano.Ledger.Conway.PParams qualified as Ledger (ConwayEraPParams (..))
import Cardano.Ledger.Conway.Tx qualified as Ledger (tierRefScriptFee)
import Control.Applicative ((<|>))
import Control.Lens ((^.))
import Data.Default (Default (..))
import Data.List (nub, nubBy)
import Data.Map.Strict qualified as Map
import GeniusYield.Imports
import GeniusYield.Transaction.BodyContent
import GeniusYield.Transaction.CBOR
import GeniusYield.Types.AccountBalance
import GeniusYield.Types.Address
import GeniusYield.Types.BuildScript
import GeniusYield.Types.BuildWitness
import GeniusYield.Types.Era
import GeniusYield.Types.Governance (GYProposalProcedurePB, GYTxVotingProcedures)
import GeniusYield.Types.ProtocolParameters
import GeniusYield.Types.PubKeyHash
import GeniusYield.Types.Redeemer
import GeniusYield.Types.Script
import GeniusYield.Types.Slot
import GeniusYield.Types.SubTx
import GeniusYield.Types.TxCert.Internal
import GeniusYield.Types.TxIn
import GeniusYield.Types.TxMetadata
import GeniusYield.Types.TxOut
import GeniusYield.Types.TxOutRef (GYTxOutRef)
import GeniusYield.Types.TxWdrl
import GeniusYield.Types.UTxO
import GeniusYield.Types.Value
import Text.Printf qualified as Printf

{- | What only transactions in the format of the Dijkstra era can have, see 'gytxecEra'.

Start from 'mempty', so that code keeps working when there are more fields.
-}
data GYTxDijkstraFeatures v = GYTxDijkstraFeatures
  { gytxdfGuards :: ![(GYBuildScript v, GYRedeemer)]
  -- ^ Scripts that must approve the transaction: simple scripts or Plutus V4 scripts. A script runs once, with the first redeemer given for it.
  , gytxdfDirectDeposits :: !(Map GYStakeAddress Natural)
  -- ^ Lovelace to put into accounts.
  , gytxdfAccountBalances :: !(Map GYStakeAddress GYAccountBalanceRange)
  -- ^ What accounts must hold before the withdrawals, certificates and deposits of this transaction.
  , gytxdfStartingAccountBalances :: !(Map GYStakeAddress GYAccountBalanceRange)
  -- ^ What accounts must hold before the inner transactions as well. An inner transaction can not have this.
  , gytxdfTopLevelGuards :: ![GYTopLevelGuard]
  -- ^ Guards that the outermost transaction must have. For an inner transaction, that is the one which carries it.
  }
  deriving stock (Eq, Show)

instance Semigroup (GYTxDijkstraFeatures v) where
  GYTxDijkstraFeatures g1 d1 b1 s1 t1 <> GYTxDijkstraFeatures g2 d2 b2 s2 t2 =
    GYTxDijkstraFeatures
      (uniqueGuards $ g1 <> g2)
      (Map.unionWith (+) d1 d2)
      (Map.unionWith (<>) b1 b2)
      (Map.unionWith (<>) s1 s2)
      (nub $ t1 <> t2)

instance Monoid (GYTxDijkstraFeatures v) where
  mempty = GYTxDijkstraFeatures mempty mempty mempty mempty mempty

-- | A guard runs once. We cannot combine redeemers, so we pick the first.
uniqueGuards :: [(GYBuildScript v, GYRedeemer)] -> [(GYBuildScript v, GYRedeemer)]
uniqueGuards = nubBy ((==) `on` mintingPolicyIdFromWitness . fst)

{- | An *almost* finalized Tx.

This is fully balanced _except_ potentially missing an ada change output, and missing the exact fee.
Both of these will be set by 'GeniusYield.Transaction.finalizeGYBalancedTx'.

Before coin selection, it also stands for what a skeleton says: without added inputs, change and collateral.
-}
data GYBalancedTx v = GYBalancedTx
  { gybtxIns :: ![GYTxInDetailed v]
  , gybtxCollaterals :: !GYUTxOs
  , gybtxOuts :: ![GYTxOut v]
  , gybtxMint :: !(Maybe (GYValue, [(GYBuildScript v, GYRedeemer)]))
  , gybtxWdrls :: ![GYTxWdrl v]
  , gybtxCerts :: ![GYTxCert' v]
  , gybtxInvalidBefore :: !(Maybe GYSlot)
  , gybtxInvalidAfter :: !(Maybe GYSlot)
  , gybtxSigners :: !(Set GYPubKeyHash)
  , gybtxRefIns :: !GYUTxOs
  , gybtxMetadata :: !(Maybe GYTxMetadata)
  , gybtxVotingProcedures :: !(GYTxVotingProcedures v)
  , gybtxProposalProcedures :: ![(GYProposalProcedurePB, GYTxBuildWitness v)]
  , gybtxDonation :: !Natural
  , gybtxDijkstraFeatures :: !(GYTxDijkstraFeatures v)
  , gybtxSubTxs :: ![GYSubTx]
  -- ^ Inner transactions, in the order in which the ledger applies them.
  , gybtxSubTxUtxos :: !GYUTxOs
  -- ^ The inputs and reference inputs of the inner transactions.
  }

-- | A further detailed version of 'GYTxIn', containing all information about a UTxO.
data GYTxInDetailed v = GYTxInDetailed
  { gyTxInDet :: !(GYTxIn v)
  , gyTxInDetAddress :: !GYAddress
  , gyTxInDetValue :: !GYValue
  , gyTxInDetDatum :: !GYOutDatum
  , gyTxInDetScriptRef :: !(Maybe GYAnyScript)
  }
  deriving (Eq, Show)

utxoFromTxInDetailed :: GYTxInDetailed v -> GYUTxO
utxoFromTxInDetailed (GYTxInDetailed (GYTxIn ref _witns) addr val d ms) = GYUTxO ref addr val d ms

utxoToTxInDetailed :: GYUTxO -> GYTxInWitness v -> GYTxInDetailed v
utxoToTxInDetailed utxo witns = GYTxInDetailed (GYTxIn (utxoRef utxo) witns) (utxoAddress utxo) (utxoValue utxo) (utxoOutDatum utxo) (utxoRefScript utxo)

-- | Extra configuration for transaction building.
data GYTxExtraConfiguration v = GYTxExtraConfiguration
  { gytxecEra :: !GYEra
  -- ^ The era whose format the transaction has, 'GYConway' by default. A network accepts the Dijkstra format from its Dijkstra hard fork on, and still accepts the Conway format then. Plutus V4 scripts need the Dijkstra format.
  , gytxecUtxoInputMapper :: GYUTxO -> GYTxInDetailed v
  -- ^ When coin selection selects additional UTxOs, this function is used to map them to 'GYTxInDetailed'. This in particular is useful, when inputs are selected from a contract based wallet.
  , gytxecPreBodyContentMapper :: forall era. Exp.Era era -> Exp.TxBodyContent (LedgerEra era) -> Exp.TxBodyContent (LedgerEra era)
  -- ^ This function is called on the 'Exp.TxBodyContent' before submitting it to 'makeTransactionBodyAutoBalanceWrapper'.
  , gytxecPostBodyContentMapper :: forall era. Exp.Era era -> Exp.TxBodyContent (LedgerEra era) -> Exp.TxBodyContent (LedgerEra era)
  -- ^ This function is called on the 'Exp.TxBodyContent' after submitting it to 'makeTransactionBodyAutoBalanceWrapper'.
  , gytxecFeeUtxo :: Maybe GYUTxO
  -- ^ UTxO to use for fees.
  }

instance Default (GYTxExtraConfiguration v) where
  def =
    GYTxExtraConfiguration
      { gytxecEra = GYConway
      , gytxecUtxoInputMapper = \GYUTxO {utxoRef, utxoAddress, utxoValue, utxoOutDatum, utxoRefScript} ->
          GYTxInDetailed
            { -- It is assumed the 'GYUTxOs' arg designates key wallet utxos.
              gyTxInDet = GYTxIn utxoRef GYTxInWitnessKey
            , gyTxInDetAddress = utxoAddress
            , gyTxInDetValue = fst $ valueSplitSign utxoValue -- TODO: Is this split required?
            , gyTxInDetDatum = utxoOutDatum
            , gyTxInDetScriptRef = utxoRefScript
            }
      , gytxecPreBodyContentMapper = const id
      , gytxecPostBodyContentMapper = const id
      , gytxecFeeUtxo = Nothing
      }

-------------------------------------------------------------------------------
-- Transaction Building Errors
-------------------------------------------------------------------------------

data GYBalancingError
  = GYBalancingErrorInsufficientFunds !GYValue
  | forall v. GYBalancingErrorNonPositiveTxOut !(GYTxOut v)
  | -- | Lovelace shortfall in constructing a change output. See: "GeniusYield.Transaction.CoinSelection.Balance.UnableToConstructChangeError"
    GYBalancingErrorChangeShortFall !Natural
  | -- | User wallet has no utxos to select.
    GYBalancingErrorEmptyOwnUTxOs

deriving stock instance Show GYBalancingError

instance Printf.PrintfArg GYBalancingError where
  formatArg = Printf.formatArg . show

instance Eq GYBalancingError where
  GYBalancingErrorInsufficientFunds v1 == GYBalancingErrorInsufficientFunds v2 = v1 == v2
  GYBalancingErrorChangeShortFall n1 == GYBalancingErrorChangeShortFall n2 = n1 == n2
  GYBalancingErrorEmptyOwnUTxOs == GYBalancingErrorEmptyOwnUTxOs = True
  GYBalancingErrorNonPositiveTxOut out1 == GYBalancingErrorNonPositiveTxOut out2 = txOutToApi out1 == txOutToApi out2
  _ == _ = False

{- | 'GYBuildTxError' may be raised when building transactions, for non-trivial errors.
Insufficient funds and similar are considered trivial transaction building errors.
-}
data GYBuildTxError
  = GYBuildTxBalancingError !GYBalancingError
  | forall era. GYBuildTxBodyErrorAutoBalance !(Exp.TxBodyErrorAutoBalance era)
  | -- | If fee UTxO is provided for in extra build configuration, then this error is raised if it's insufficient to cover for fees and ADA of subsequent change output.
    forall era. GYBuildTxFeeUtxoAdaInsufficient !(Exp.TxBodyErrorAutoBalance era)
  | -- | Execution units required is higher than the maximum as specified by protocol params.
    GYBuildTxExUnitsTooBig
      -- | Tuple of maximum execution steps & memory as given by protocol parameters.
      (Natural, Natural)
      -- | Tuple of execution steps & memory as taken by built transaction.
      (Natural, Natural)
  | -- | Transaction size is higher than the maximum as specified by protocol params.
    GYBuildTxSizeTooBig
      -- | Maximum size as specified by protocol parameters.
      !Natural
      -- | Size our built transaction took.
      !Natural
  | -- | Shortfall (in collateral inputs) for collateral requirement.
    GYBuildTxCollateralShortFall
      -- | Transaction collateral requirement.
      !Natural
      -- | Lovelaces in given collateral UTxO.
      !Natural
  | -- | Couldn't find a UTxO to use as collateral.
    GYBuildTxNoSuitableCollateral
  | -- | The transaction runs a Plutus V4 script, or one of its inputs, reference inputs or outputs has one as reference script. The Conway format cannot represent that, see 'gytxecEra'.
    GYBuildTxPlutusV4NotSupported
  | -- | A transaction in the Dijkstra format needs the protocol parameters of that era. The provider returned those of the Conway era, because the network has not forked yet or because the provider does not support them.
    GYBuildTxDijkstraParametersMissing
  | -- | The transaction has guards, direct deposits, conditions on account balances or inner transactions, or involves a simple script with a guard. The Conway format cannot represent that, see 'gytxecEra'.
    GYBuildTxDijkstraFormatNeeded
  | -- | An inner transaction can not carry transactions or have conditions on account balances before the whole bundle. Only the outermost one can.
    GYBuildTxOnlyForOutermostTx
  | -- | The transaction requires the same top-level guard with two different datums. It can name each guard only once.
    GYBuildTxTopLevelGuardConflict !GYTopLevelGuard !GYTopLevelGuard
  | -- | A mapper of the extra configuration changed what an inner transaction leaves over, by this value. Whoever carries the transaction would get it.
    GYBuildTxSubTxBalanceChanged !GYValue
  | -- | A mapper of the extra configuration added this input to an inner transaction. The builder does not know its value, so it can not balance the transaction.
    GYBuildTxSubTxUnknownInput !GYTxOutRef
  | GYBuildTxCborSimplificationError !CborSimplificationError

deriving stock instance Show GYBuildTxError

-------------------------------------------------------------------------------
-- Transaction Utilities
-------------------------------------------------------------------------------

minimumApiUTxO :: ApiProtocolParameters -> Api.TxOut Api.CtxTx ApiEra -> Natural
minimumApiUTxO pp txOut =
  fromInteger $
    coerce $
      Api.calculateMinimumUTxO Api.ShelleyBasedEraConway (conwayProtocolParameters pp) txOut

-- | The ADA that an output needs at least.
minimumUTxO :: ApiProtocolParameters -> GYTxOut v -> Natural
minimumUTxO pp txOut = minimumOutput pp $ \(_ :: Proxy era) -> do
  (Exp.TxOut out, _) <- txOutToExp @era txOut <|> txOutToExp @era txOut {gyTxOutRefS = Nothing}
  Just out

-- | Like 'minimumUTxO', for an output that is on the chain.
minimumGYUTxO :: ApiProtocolParameters -> GYUTxO -> Natural
minimumGYUTxO pp GYUTxO {..} = minimumOutput pp $ \(_ :: Proxy era) ->
  let output = outputToLedger @era utxoAddress utxoValue utxoOutDatum
   in output utxoRefScript <|> output Nothing

minimumOutput :: ApiProtocolParameters -> (forall era. Exp.IsEra era => Proxy era -> Maybe (Ledger.TxOut (LedgerEra era))) -> Natural
minimumOutput pp output = case pp of
  ConwayProtocolParameters pp' -> go Exp.ConwayEra pp'
  DijkstraProtocolParameters pp' -> go Exp.DijkstraEra pp'
 where
  go :: forall era. Exp.IsEra era => Exp.Era era -> Ledger.PParams (LedgerEra era) -> Natural
  go era pp' = Exp.obtainCommonConstraints era $ case output (Proxy @era) of
    Just out -> fromInteger $ Ledger.unCoin $ Ledger.getMinCoinTxOut pp' out
    -- Only a script that the era does not support makes the conversion fail.
    Nothing -> error "absurd: an output without a script can be converted"

-- | What a transaction pays for this many bytes of reference scripts.
refScriptFee :: Ledger.ConwayEraPParams era => Ledger.PParams era -> Int -> Ledger.Coin
refScriptFee pp =
  Ledger.tierRefScriptFee
    (Ledger.unboundRational $ pp ^. Ledger.ppRefScriptCostMultiplierG)
    (fromIntegral $ Ledger.unNonZero $ pp ^. Ledger.ppRefScriptCostStrideG)
    (Ledger.unboundRational $ pp ^. Ledger.ppMinFeeRefScriptCostPerByteL)

adjustTxOut :: (GYTxOut v -> Natural) -> GYTxOut v -> GYTxOut v
adjustTxOut minimumUTxOF = helper
 where
  helper txOut =
    let v = gyTxOutValue txOut
        needed = minimumUTxOF txOut
        contained = extractLovelace $ valueToApi v
     in if needed <= contained
          then txOut
          else
            let v' = valueFromLovelace (fromIntegral $ needed - contained) <> v
                txOut' = txOut {gyTxOutValue = v'}
             in helper txOut'

extractLovelace :: Api.Value -> Natural
extractLovelace v = case Api.selectLovelace v of Ledger.Coin n -> fromIntegral $ max 0 n
