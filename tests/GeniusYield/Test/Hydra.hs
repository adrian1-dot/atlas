module GeniusYield.Test.Hydra (
  hydraTests,
) where

import GeniusYield.GYConfig
import GeniusYield.Imports ((&))
import GeniusYield.TxBuilder
import GeniusYield.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

hydraTests :: TestTree
hydraTests =
  testGroup
    "hydra"
    [ testCase "able to query, build and submit a hydra transaction" $ do
        config <- coreConfigIO "secrets/hydra-config.json"
        aliceKey <- readPaymentSigningKey "secrets/hydra-alice.skey"
        withCfgProviders config mempty $ \provider -> do
          let nid = cfgNetworkId config
              aliceAddress = addressFromPaymentKeyHash nid $ verificationKeyHash $ getVerificationKey aliceKey
          txBody <-
            runGYTxBuilderMonadIO nid provider [aliceAddress] aliceAddress Nothing $ do
              aliceUtxos <- utxosAtAddress aliceAddress Nothing
              gyLogInfo' "" (show aliceUtxos)
              let aliceUtxo = utxosToList aliceUtxos & head
              let skel = mustHaveInput (GYTxIn (utxoRef aliceUtxo) GYTxInWitnessKey)
              buildTxBody skel
          print txBody
          txId <- runGYTxMonadIO nid provider (AGYPaymentSigningKey aliceKey) Nothing [aliceAddress] aliceAddress Nothing $ do
            signedTx <- signTxBody txBody
            submitTx signedTx
          print txId
    ]
