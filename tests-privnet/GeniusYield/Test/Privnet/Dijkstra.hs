-- | Transactions in the Dijkstra format, on a network that is past the Dijkstra hard fork.
module GeniusYield.Test.Privnet.Dijkstra (
  dijkstraTests,
) where

import Control.Monad (forM_, unless)
import Data.Default (def)
import Data.List (nub)
import Data.Maybe (fromJust)
import GeniusYield.Test.Privnet.Asserts (assertThrown)
import GeniusYield.Test.Privnet.Ctx
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
import GeniusYield.TxBuilder
import GeniusYield.Types
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCaseSteps, (@?=))

-- | Takes the era that the network was started in.
dijkstraTests :: GYEra -> Setup -> TestTree
dijkstraTests networkEra setup =
  testGroup
    "Dijkstra format"
    [ testCaseSteps "the network is in the era it was started in" $ \info -> withSetup info setup $ \ctx -> do
        params <- ctxRunQuery ctx protocolParams
        networkEra @?= case params of
          ConwayProtocolParameters _ -> GYConway
          DijkstraProtocolParameters _ -> GYDijkstra
    , testCaseSteps "a script that is used and also stored in an output" $ \info -> withSetup info setup $ \ctx -> do
        let user = ctxUserF ctx
            skeleton =
              mustMint @'PlutusV3 (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV3) unitRedeemer "V3" 1
                <> mustHaveOutput (mkGYTxOutNoDatum (userAddr user) $ valueFromLovelace 5_000_000) {gyTxOutRefS = Just $ GYPlutusScript alwaysSucceedsV3}
        forM_ (GYConway : [GYDijkstra | networkEra == GYDijkstra]) $ \format -> do
          info $ "Format: " <> show format
          body <- ctxRunBuilder ctx user $ buildTxBodyWithExtraConfiguration def {gytxecEra = format} skeleton
          ctxRun ctx user $ signAndSubmitConfirmed_ body
    , testCaseSteps "the mempool is listed once" $ \info -> withSetup info setup $ \ctx -> do
        let user = ctxUserF ctx
            -- The transaction can get into a block before we look.
            attempt :: Int -> IO ()
            attempt 0 = assertFailure "The transaction was never in the mempool"
            attempt n = do
              body <- ctxRunBuilder ctx user $ buildTxBody @'PlutusV2 $ mustHaveOutput $ mkGYTxOutNoDatum (userAddr $ ctxUser2 ctx) (valueFromLovelace 5_000_000)
              txId <- ctxRun ctx user $ signTxBody body >>= submitTx
              listed <- timeout 20_000_000 $ map (txBodyTxId . getTxBody) <$> gyGetMempoolTxs (ctxProviders ctx)
              ctxRun ctx user $ awaitTxConfirmed txId
              case listed of
                Nothing -> assertFailure "The mempool is still being listed after 20 seconds"
                Just txIds -> do
                  info $ "In the mempool: " <> show txIds
                  txIds @?= nub txIds
                  unless (txId `elem` txIds) $ attempt $ n - 1
        attempt 5
    , onDijkstra "payment" $ \info ctx -> do
        let user = ctxUserF ctx
        (txId, body) <- submit ctx user $ mustHaveOutput $ mkGYTxOutNoDatum (userAddr $ ctxUser2 ctx) (valueFromLovelace 5_000_000)
        info $ "Paid with the transaction " <> show txId
        txBodyEra body @?= GYDijkstra
    , onDijkstra "Plutus V4: mint" $ \info ctx -> do
        (txId, _) <- submit ctx (ctxUserF ctx) $ mustMint (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV4) unitRedeemer "V4" 1
        info $ "Minted with the transaction " <> show txId
    , onDijkstra "Plutus V4: lock and spend, with the script in the transaction" $ \info ctx -> do
        let user = ctxUserF ctx
        lockedRef <- lock ctx user Nothing
        (txId, _) <- submit ctx user $ mustHaveInput $ GYTxIn lockedRef $ GYTxInWitnessScript (GYBuildPlutusScriptInlined alwaysSucceedsV4) Nothing unitRedeemer
        info $ "Spent with the transaction " <> show txId
    , onDijkstra "Plutus V4: lock and spend, with a reference script" $ \info ctx -> do
        let user = ctxUserF ctx
        lockedRef <- lock ctx user $ Just $ GYPlutusScript alwaysSucceedsV4
        locked <- ctxRunQuery ctx $ utxoAtTxOutRef' lockedRef
        assertEqual "The node returns the reference script" (Just $ GYPlutusScript alwaysSucceedsV4) (utxoRefScript locked)
        (txId, _) <- submit ctx user $ mustHaveInput $ GYTxIn lockedRef $ GYTxInWitnessScript (GYBuildPlutusScriptReference lockedRef alwaysSucceedsV4) Nothing unitRedeemer
        info $ "Spent with the transaction " <> show txId
    , testCaseSteps "refused before the hard fork" $ \info -> withSetup info setup $ \ctx ->
        ctxRunQuery ctx protocolParams >>= \case
          DijkstraProtocolParameters _ -> info "Skipped: the network is past the hard fork"
          ConwayProtocolParameters _ ->
            assertThrown (\case GYBuildTxException GYBuildTxDijkstraParametersMissing -> True; _ -> False) $
              build ctx (ctxUserF ctx) mempty
    ]
 where
  onDijkstra name test = testCaseSteps name $ \info -> withSetup info setup $ \ctx ->
    ctxRunQuery ctx protocolParams >>= \case
      ConwayProtocolParameters _ -> info "Skipped: the network is in the Conway era"
      DijkstraProtocolParameters _ -> test info ctx

  build :: Ctx -> User -> GYTxSkeleton 'PlutusV2 -> IO GYTxBody
  build ctx user = ctxRunBuilder ctx user . buildTxBodyWithExtraConfiguration def {gytxecEra = GYDijkstra}

  submit ctx user skeleton = do
    body <- build ctx user skeleton
    txId <- ctxRun ctx user $ signAndSubmitConfirmed body
    pure (txId, body)

  lock ctx user refScript = do
    let addr = addressFromValidatorHash (ctxNetworkId ctx) $ scriptHash alwaysSucceedsV4
    (txId, _) <- submit ctx user $ mustHaveOutput (mkGYTxOutNoDatum addr $ valueFromLovelace 10_000_000) {gyTxOutRefS = refScript}
    pure $ txOutRefFromTuple (txId, 0)

alwaysSucceedsV3 :: GYScript 'PlutusV3
alwaysSucceedsV3 = fromJust $ scriptFromCBOR "46450101002499"

-- | @(program 1.1.0 (lam ctx (con unit ())))@
alwaysSucceedsV4 :: GYScript 'PlutusV4
alwaysSucceedsV4 = fromJust $ scriptFromCBOR "46450101002499"
