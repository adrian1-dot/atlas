-- | Transactions that carry others, as in CIP-0118. The network must be past the Dijkstra hard fork.
module GeniusYield.Test.Privnet.NestedTxs (
  nestedTxsTests,
) where

import Control.Monad (forM_)
import Data.Default (def)
import Data.List (isInfixOf)
import Data.Maybe (fromJust)
import GeniusYield.Providers.Common (SubmitTxException (..))
import GeniusYield.Test.Privnet.Asserts (assertThrown)
import GeniusYield.Test.Privnet.Ctx
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Test.Privnet.Stake.Utils (registerStakeCredentialSteps, resolveStakeAddress)
import GeniusYield.Transaction (GYCoinSelectionStrategy (..))
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
import GeniusYield.TxBuilder
import GeniusYield.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCaseSteps, (@?=))

nestedTxsTests :: Setup -> TestTree
nestedTxsTests setup =
  testGroup
    "Nested transactions"
    [ onDijkstra "an offer of a token for ada, taken by another user" $ \info ctx -> do
        let maker = ctxUser2 ctx
            taker = ctxUserF ctx
            price = valueFromLovelace 20_000_000
        _ <- submit ctx maker $ mintV4 "offered" 5
        let offered = valueSingleton (tokenV4 "offered") 3
        offer <- buildInner ctx maker offered price $ mustHaveOutput $ mkGYTxOutNoDatum (userAddr maker) price
        info $ "The offer: " <> show (subTxId offer)
        makerBefore <- balance ctx maker
        takerBefore <- balance ctx taker
        body <- submit ctx taker $ mustHaveSubTx offer
        info $ "Taken by the transaction " <> show (txBodyTxId body)
        makerAfter <- balance ctx maker
        takerAfter <- balance ctx taker
        makerAfter `valueMinus` makerBefore @?= price `valueMinus` offered
        takerAfter `valueMinus` takerBefore @?= offered `valueMinus` price `valueMinus` txBodyFeeValue body
        info "It can not be taken twice"
        assertThrown (\case GYQueryUTxOException (GYNoUtxoAtRef _) -> True; _ -> False) $ build ctx taker $ mustHaveSubTx offer
    , onDijkstra "a user without ada for the fee" $ \info ctx -> do
        user <- newTempUserCtx ctx (ctxUserF ctx) (valueFromLovelace 5_000_000) CreateUserConfig {cucGenerateCollateral = False, cucGenerateStakeKey = False}
        payment <- buildInner ctx user (valueFromLovelace 5_000_000) mempty mempty
        subTxUTxOs payment @?= mempty
        body <- submit ctx (ctxUserF ctx) $ mustHaveSubTx payment
        info $ "Everything was paid with the transaction " <> show (txBodyTxId body)
        balance ctx user >>= (@?= mempty)
    , onDijkstra "V4 scripts inside: mint, spend and guard, with calculated budgets" $ \info ctx -> do
        let maker = ctxUser2 ctx
            scriptAddr = addressFromValidatorHash (ctxNetworkId ctx) $ scriptHash alwaysSucceedsV4
        locked <- submit ctx maker $ mustHaveOutput (mkGYTxOutNoDatum scriptAddr $ valueFromLovelace 15_000_000) {gyTxOutRefS = Just $ GYPlutusScript alwaysSucceedsV4}
        let ref = txOutRefFromTuple (txBodyTxId locked, 0)
            script = GYBuildPlutusScriptReference ref alwaysSucceedsV4
        tx <-
          buildInner ctx maker mempty mempty $
            mustHaveInput (GYTxIn ref $ GYTxInWitnessScript script Nothing unitRedeemer)
              <> mustMint (GYBuildPlutusScript script) unitRedeemer "inner" 1
              <> mustBeGuardedBy (GYBuildPlutusScript script) unitRedeemer
        body <- submit ctx (ctxUserF ctx) $ mustHaveSubTx tx
        info $ "Spent by the transaction " <> show (txBodyTxId body)
        info "A script that fails is noticed when the inner transaction is built"
        assertThrown (\case GYBuildTxException (GYBuildTxBodyErrorAutoBalance e) -> "TxBodyScriptExecutionError" `isInfixOf` show e; _ -> False) $
          buildInner ctx maker mempty mempty $
            mustBeGuardedBy (inlined alwaysFailsV4) unitRedeemer
    , onDijkstra "two inner transactions that need each other" $ \info ctx -> do
        let a = ctxUser2 ctx
            b = ctxUser3 ctx
        _ <- submit ctx a $ mintV4 "swap" 1
        let swapped = valueSingleton (tokenV4 "swap") 1
            price = valueFromLovelace 7_000_000
            withAda = swapped <> valueFromLovelace 2_000_000
        sell <- buildInner ctx a swapped price $ mustHaveOutput $ mkGYTxOutNoDatum (userAddr a) price
        buy <- buildInner ctx b price swapped $ mustHaveOutput $ mkGYTxOutNoDatum (userAddr b) withAda
        info "Next to a V3 script, the outer transaction must balance on its own"
        assertThrown (\e -> "LegacyTopLevelBalance" `isInfixOf` show (e :: GYTxMonadException)) $
          build ctx (ctxUserF ctx) $
            mustHaveSubTx sell <> mintV3
        body <- submit ctx (ctxUserF ctx) $ foldMap mustHaveSubTx [sell, buy] <> mintV3
        txBodySubTxs body @?= [sell, buy]
        balance ctx b >>= \owned -> assertBool "The token arrived" $ valueAssetClass owned (tokenV4 "swap") == 1
        info $ "Swapped by the transaction " <> show (txBodyTxId body)
    , onDijkstra "guards that the outer transaction must have" $ \info ctx -> do
        let maker = ctxUser2 ctx
            taker = ctxUserF ctx
            simple = RequireSignature $ userPaymentPkh taker
            guards =
              [ (GYTopLevelGuardKey $ toPubKeyHash $ userPaymentPkh taker, mustBeSignedBy $ userPaymentPkh taker)
              , (GYTopLevelGuardSimpleScript $ hashSimpleScript simple, mustBeGuardedBy (GYBuildSimpleScript $ GYBuildSimpleScriptInlined simple) unitRedeemer)
              , (GYTopLevelGuardPlutusScript (scriptHash alwaysSucceedsV4) (datumFromPlutusData (42 :: Integer)), mustBeGuardedBy (inlined alwaysSucceedsV4) unitRedeemer)
              ]
        tx <- buildInner ctx maker mempty mempty $ foldMap (mustHaveTopLevelGuard . fst) guards
        info "Refused without one of them"
        forM_ [0 .. 2] $ \missing -> do
          incomplete <- build ctx taker $ mustHaveSubTx tx <> mconcat [guard' | (i, (_, guard')) <- zip [0 :: Int ..] guards, i /= missing]
          refusedFor "MissingRequiredGuards" $ ctxRun ctx taker $ signAndSubmitConfirmed_ incomplete
        body <- submit ctx taker $ mustHaveSubTx tx <> foldMap snd guards
        info $ "Accepted: " <> show (txBodyTxId body)
    , onDijkstra "a script carried by another part of the bundle" $ \info ctx -> do
        let maker = ctxUser2 ctx
        created <- submit ctx maker $ mustHaveOutput (mkGYTxOutNoDatum (userAddr maker) $ valueFromLovelace 15_000_000) {gyTxOutRefS = Just $ GYPlutusScript alwaysSucceedsV4}
        tx <- buildInner ctx maker mempty mempty $ mintV4 "carried" 1
        body <- submit ctx (ctxUserF ctx) $ mustHaveSubTx tx <> mustHaveRefInput (txOutRefFromTuple (txBodyTxId created, 0))
        info $ "The outer transaction has it as reference script: " <> show (txBodyTxId body)
    , onDijkstra "account balances before and between the transactions" $ \info ctx -> do
        let user = ctxUserF ctx
        owner <- newTempUserCtx ctx user (valueFromLovelace 100_000_000) CreateUserConfig {cucGenerateCollateral = False, cucGenerateStakeKey = True}
        registerStakeCredentialSteps GYRandomImproveMultiAsset owner Nothing info ctx
        let account = resolveStakeAddress (ctxNetworkId ctx) owner Nothing
        tx <- buildInner ctx (ctxUser2 ctx) mempty (valueFromLovelace 3_000_000) $ mustHaveDirectDeposit account 3_000_000
        body <- submit ctx user $ mustHaveSubTx tx <> mustHaveStartingAccountBalance @'PlutusV4 account (accountBalanceExactly 0) <> mustHaveAccountBalance account (accountBalanceExactly 3_000_000)
        info $ "Deposited by the inner transaction of " <> show (txBodyTxId body)
        deposited <- ctxRunQuery ctx $ stakeAddressInfo account
        fmap gyStakeAddressInfoAvailableRewards deposited @?= Just 3_000_000
        next <- buildInner ctx (ctxUser2 ctx) mempty mempty mempty
        wrong <- build ctx user $ mustHaveSubTx next <> mustHaveStartingAccountBalance @'PlutusV4 account (accountBalanceExactly 0)
        refusedFor "AccountBalanceIntervals" $ ctxRun ctx user $ signAndSubmitConfirmed_ wrong
    ]
 where
  onDijkstra name test = testCaseSteps name $ \info -> withSetup info setup $ \ctx ->
    ctxRunQuery ctx protocolParams >>= \case
      ConwayProtocolParameters _ -> info "Skipped: the network is in the Conway era"
      DijkstraProtocolParameters _ -> test info ctx

  build :: Ctx -> User -> GYTxSkeleton v -> IO GYTxBody
  build ctx user = ctxRunBuilder ctx user . buildTxBodyWithExtraConfiguration def {gytxecEra = GYDijkstra}

  submit :: Ctx -> User -> GYTxSkeleton v -> IO GYTxBody
  submit ctx user skeleton = do
    body <- build ctx user skeleton
    ctxRun ctx user $ signAndSubmitConfirmed_ body
    pure body

  buildInner :: Ctx -> User -> GYValue -> GYValue -> GYTxSkeleton 'PlutusV4 -> IO GYSubTx
  buildInner ctx user given wanted skeleton = do
    body <- ctxRunBuilder ctx user $ buildSubTxBody @'PlutusV4 given wanted skeleton
    pure $ signGYSubTxBody body [userPaymentSKey user]

  balance ctx user = foldMapUTxOs utxoValue <$> ctxRunQuery ctx (utxosAtAddress (userAddr user) Nothing)

  refusedFor reason = assertThrown $ \(SubmitTxException e) -> reason `isInfixOf` show e

tokenV4 :: GYTokenName -> GYAssetClass
tokenV4 = GYToken $ mintingPolicyId alwaysSucceedsV4

mintV4 :: GYTokenName -> Integer -> GYTxSkeleton 'PlutusV4
mintV4 = mustMint (inlined alwaysSucceedsV4) unitRedeemer

mintV3 :: GYTxSkeleton 'PlutusV3
mintV3 = mustMint (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV3) unitRedeemer "V3" 1

inlined :: GYScript 'PlutusV4 -> GYBuildScript 'PlutusV4
inlined = GYBuildPlutusScript . GYBuildPlutusScriptInlined

alwaysSucceedsV3 :: GYScript 'PlutusV3
alwaysSucceedsV3 = fromJust $ scriptFromCBOR "46450101002499"

-- | @(program 1.1.0 (lam ctx (con unit ())))@
alwaysSucceedsV4 :: GYScript 'PlutusV4
alwaysSucceedsV4 = fromJust $ scriptFromCBOR "46450101002499"

-- | @(program 1.1.0 (lam ctx (error)))@
alwaysFailsV4 :: GYScript 'PlutusV4
alwaysFailsV4 = fromJust $ scriptFromCBOR "46450101002601"
