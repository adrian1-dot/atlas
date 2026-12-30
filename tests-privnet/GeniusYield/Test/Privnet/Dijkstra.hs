-- | Transactions in the Dijkstra format, on a network that is past the Dijkstra hard fork.
module GeniusYield.Test.Privnet.Dijkstra (
  dijkstraTests,
) where

import Data.Default (def)
import Data.Maybe (fromJust)
import GeniusYield.Test.Privnet.Asserts (assertThrown)
import GeniusYield.Test.Privnet.Ctx
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
import GeniusYield.TxBuilder
import GeniusYield.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCaseSteps, (@?=))

dijkstraTests :: Setup -> TestTree
dijkstraTests setup =
  testGroup
    "Dijkstra format"
    [ onDijkstra "payment" $ \info ctx -> do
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

-- | @(program 1.1.0 (lam ctx (con unit ())))@
alwaysSucceedsV4 :: GYScript 'PlutusV4
alwaysSucceedsV4 = fromJust $ scriptFromCBOR "46450101002499"
