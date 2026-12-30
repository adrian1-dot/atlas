module GeniusYield.Test.Providers.Hydra (
  hydraProviderTests,
) where

import Data.Aeson (Value, object, (.=))
import Data.Either (isLeft)
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import GeniusYield.Providers.Hydra (hydraSubmitAnswer)
import GeniusYield.Types (GYTxId)

-- The messages follow the schema of hydra-node 2.5.0.
hydraProviderTests :: TestTree
hydraProviderTests =
  testGroup
    "Hydra: the answer to a submitted transaction"
    [ testCase "It is accepted" $
        answer (valid ours) @?= Just (Right ())
    , testCase "It is rejected" $
        answer (invalid ours) @?= Just (Left "TxInvalid: {\"validationError\":{\"reason\":\"some reason\"}}")
    , testCase "The head is not open" $
        rejects $
          failed ours
    , testCase "The input can not be read" $
        rejects $
          object ["tag" .= t "InvalidInput", "reason" .= t "some reason", "input" .= t "some input"]
    , testCase "Transactions of others are skipped" $
        map answer [valid other, invalid other, failed other] @?= [Nothing, Nothing, Nothing]
    , testCase "Other messages are skipped" $
        map answer [object ["tag" .= t "Greetings"], object ["tag" .= t "SnapshotConfirmed", "headId" .= t "00"], object []] @?= [Nothing, Nothing, Nothing]
    ]
 where
  answer = hydraSubmitAnswer ours
  rejects = assertBool "It is not rejected" . maybe False isLeft . answer
  t = id @Text

  valid, invalid, failed :: GYTxId -> Value
  valid txId = object ["tag" .= t "TxValid", "headId" .= t "00", "transactionId" .= txId]
  invalid txId = object ["tag" .= t "TxInvalid", "utxo" .= object ["some" .= t "output"], "transaction" .= tx txId, "validationError" .= object ["reason" .= t "some reason"]]
  failed txId = object ["tag" .= t "CommandFailed", "clientInput" .= object ["tag" .= t "NewTx", "transaction" .= tx txId]]
  tx txId = object ["type" .= t "Tx ConwayEra", "description" .= t "", "cborHex" .= t "00", "txId" .= txId]

  ours, other :: GYTxId
  ours = "4293386fef391299c9886dc0ef3e8676cbdbc2c9f2773507f1f838e00043a189"
  other = "45e7172a4ff66f6e6236ca910182ac4e391f8b8a7cb8c22a26c489981dd7a0b9"
