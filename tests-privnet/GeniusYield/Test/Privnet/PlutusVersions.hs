-- | Which versions of Plutus a node accepts together in one transaction.
module GeniusYield.Test.Privnet.PlutusVersions (
  plutusVersionsTests,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.AnyScriptWitness qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as Ledger
import Control.Exception (try)
import Control.Monad (forM_)
import Data.Default (def)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import GeniusYield.Test.Privnet.Ctx
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Transaction.BodyContent
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
import GeniusYield.TxBuilder
import GeniusYield.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCaseSteps)

plutusVersionsTests :: Setup -> TestTree
plutusVersionsTests setup =
  testGroup
    "Plutus versions in one transaction"
    [ testCaseSteps "V1, V2 and V3" $ \info -> withSetup info setup $ \ctx -> do
        dijkstra <- isDijkstra ctx
        forM_ (GYConway : [GYDijkstra | dijkstra]) $ \format -> do
          txId <- submit ctx def {gytxecEra = format} $ mintV1 <> mintV2 @'PlutusV1 <> mintV3
          info $ show format <> " format: " <> show txId
    , onDijkstra "V1, V2, V3 and V4" $ \info ctx -> do
        txId <- submit ctx def {gytxecEra = GYDijkstra} $ mintV1 <> mintV2 @'PlutusV1 <> mintV3 <> mintV4
        info $ show txId
    , onDijkstra "V3 next to a script guard is refused" $ \_ ctx ->
        refusedFor "GuardScriptHashesNotSupported" $
          submit ctx (withMapper $ \case Exp.DijkstraEra -> addGuard; Exp.ConwayEra -> id) (mintV3 @'PlutusV2)
    , onDijkstra "V3 outside, an inner transaction without Plutus" $ \info ctx -> do
        (ref, config) <- nested ctx Nothing
        txId <- submit ctx config $ mustHaveRefInput ref <> mintV3
        info $ show txId
    , onDijkstra "V3 outside, V4 in the inner transaction" $ \info ctx -> do
        (ref, config) <- nested ctx $ Just $ GYBuildPlutusScriptInlined alwaysSucceedsV4
        txId <- submit ctx config $ mustHaveRefInput ref <> mintV3
        info $ show txId
    , onDijkstra "V4 outside, V4 in the inner transaction" $ \info ctx -> do
        (ref, config) <- nested ctx $ Just $ GYBuildPlutusScriptInlined alwaysSucceedsV4
        txId <- submit ctx config $ mustHaveRefInput ref <> mintV4
        info $ show txId
    , onDijkstra "V3 in the inner transaction is refused" $ \_ ctx -> do
        (ref, config) <- nested ctx $ Just $ GYBuildPlutusScriptInlined alwaysSucceedsV3
        refusedFor "UnsupportedScriptInSubTx" $ submit ctx config $ mustHaveRefInput ref <> mintV4
    ]
 where
  isDijkstra ctx =
    ctxRunQuery ctx protocolParams >>= \case
      ConwayProtocolParameters _ -> pure False
      DijkstraProtocolParameters _ -> pure True

  onDijkstra name test = testCaseSteps name $ \info -> withSetup info setup $ \ctx -> do
    dijkstra <- isDijkstra ctx
    if dijkstra then test info ctx else info "Skipped: the network is in the Conway era"

  submit ctx config skeleton = do
    body <- ctxRunBuilder ctx (ctxUserF ctx) $ buildTxBodyWithExtraConfiguration config skeleton
    ctxRun ctx (ctxUserF ctx) $ signAndSubmitConfirmed body

  mint script name = mustMint (GYBuildPlutusScript script) unitRedeemer name 1

  mintV1 :: GYTxSkeleton 'PlutusV1
  mintV1 = mint (GYBuildPlutusScriptInlined alwaysSucceedsV1) "V1"

  mintV2 :: VersionIsGreaterOrEqual 'PlutusV2 v => GYTxSkeleton v
  mintV2 = mint (GYBuildPlutusScriptInlined alwaysSucceedsV2) "V2"

  mintV3 :: VersionIsGreaterOrEqual 'PlutusV3 v => GYTxSkeleton v
  mintV3 = mint (GYBuildPlutusScriptInlined alwaysSucceedsV3) "V3"

  mintV4 :: VersionIsGreaterOrEqual 'PlutusV4 v => GYTxSkeleton v
  mintV4 = mint (GYBuildPlutusScriptInlined alwaysSucceedsV4) "V4"

refusedFor :: String -> IO GYTxId -> Assertion
refusedFor reason action =
  try action >>= \case
    Left (e :: GYTxMonadException) -> assertBool (show e) $ reason `isInfixOf` show e
    Right txId -> assertFailure $ "Expected " <> reason <> ", but the node accepted " <> show txId

withMapper :: (forall era. Exp.Era era -> Exp.TxBodyContent (LedgerEra era) -> Exp.TxBodyContent (LedgerEra era)) -> GYTxExtraConfiguration v
withMapper mapper = def {gytxecEra = GYDijkstra, gytxecPreBodyContentMapper = mapper}

addGuard :: Exp.TxBodyContent (LedgerEra Exp.DijkstraEra) -> Exp.TxBodyContent (LedgerEra Exp.DijkstraEra)
addGuard = Exp.setTxGuards $ either (error . show) id $ Exp.mkTxGuards [(Ledger.ScriptHashObj $ scriptHashToLedger $ hashSimpleScript guardScript, Just witness)]
 where
  guardScript = RequireAllOf []
  witness = fromJust $ guardWitnessToExp @Exp.DijkstraEra (GYBuildSimpleScript @'PlutusV4 $ GYBuildSimpleScriptInlined guardScript) unitRedeemer

{- | An inner transaction in which the second user sends an output to themself and may mint with a script. It balances
on its own. The outer transaction must have the returned output as reference input, so that the builder knows it.
-}
nested :: Ctx -> Maybe (GYBuildPlutusScript 'PlutusV2) -> IO (GYTxOutRef, GYTxExtraConfiguration 'PlutusV2)
nested ctx mscript = do
  let user = ctxUserF ctx
      inner = ctxUser2 ctx
  body <- ctxRunBuilder ctx user $ buildTxBody @'PlutusV2 $ mustHaveOutput $ mkGYTxOutNoDatum (userAddr inner) (valueFromLovelace 10_000_000)
  txId <- ctxRun ctx user $ signAndSubmitConfirmed body
  let isOurs utxo = utxoAddress utxo == userAddr inner && fst (txOutRefToTuple $ utxoRef utxo) == txId
      ref = utxoRef $ head $ filter isOurs $ utxosToList $ txBodyUTxOs body
  pp <-
    ctxRunQuery ctx protocolParams >>= \case
      DijkstraProtocolParameters pp -> pure pp
      ConwayProtocolParameters _ -> fail "The network is in the Conway era"
  let policy = mintingPolicyIdFromWitness . GYBuildPlutusScript <$> mscript
      minted = foldMap (\pid -> valueSingleton (GYToken pid "inner") 1) policy
      out = fst $ fromJust $ txOutToExp @Exp.DijkstraEra $ mkGYTxOutNoDatum @'PlutusV2 (userAddr inner) $ valueFromLovelace 10_000_000 <> minted
      mintValue =
        Exp.TxMintValue $
          Map.fromList
            [ (mintingPolicyIdToApi pid, (Api.PolicyAssets $ Map.singleton (tokenNameToApi "inner") (Api.Quantity 1), withBudget $ fromJust $ mintingWitnessToExp @Exp.DijkstraEra (GYBuildPlutusScript script) unitRedeemer))
            | Just script <- [mscript]
            , Just pid <- [policy]
            ]
      content =
        Exp.defaultSubTxBodyContent
          { Exp.subTxIns = [(txOutRefToApi ref, Exp.AnyKeyWitnessPlaceholder)]
          , Exp.subTxOuts = [out]
          , Exp.subTxMintValue = mintValue
          , Exp.subTxProtocolParams = Just pp
          }
  subTx <- either (fail . show) pure $ Exp.makeSignedSubTx [toShelleyWitnessSigningKey $ userPaymentSKey inner] content
  pure (ref, withMapper $ \case Exp.DijkstraEra -> Exp.setTxSignedSubTransactions [subTx]; Exp.ConwayEra -> id)
 where
  -- Nobody calculates the budget of an inner script for us.
  withBudget :: Exp.AnyScriptWitness era -> Exp.AnyScriptWitness era
  withBudget = \case
    Exp.AnyScriptWitnessPlutus (Exp.AnyPlutusMintingScriptWitness (Exp.PlutusScriptWitness lang script datum redeemer _)) ->
      Exp.AnyScriptWitnessPlutus $ Exp.AnyPlutusMintingScriptWitness $ Exp.PlutusScriptWitness lang script datum redeemer $ Api.ExecutionUnits 10_000_000 10_000
    other -> other

alwaysSucceedsV1 :: GYScript 'PlutusV1
alwaysSucceedsV1 = fromJust $ scriptFromCBOR "4e4d01000033222220051200120011"

alwaysSucceedsV2 :: GYScript 'PlutusV2
alwaysSucceedsV2 = fromJust $ scriptFromCBOR "4e4d01000033222220051200120011"

alwaysSucceedsV3 :: GYScript 'PlutusV3
alwaysSucceedsV3 = fromJust $ scriptFromCBOR "46450101002499"

-- | @(program 1.1.0 (lam ctx (con unit ())))@
alwaysSucceedsV4 :: GYScript 'PlutusV4
alwaysSucceedsV4 = fromJust $ scriptFromCBOR "46450101002499"
