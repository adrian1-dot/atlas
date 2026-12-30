module GeniusYield.Test.Providers.Ogmios (
  ogmiosProviderTests,
) where

import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Api qualified as Ledger
import Control.Lens ((.~))
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Function ((&))
import Data.Maybe (fromJust)
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import GeniusYield.Providers.Ogmios (ogmiosProposalsFromJSON)
import GeniusYield.Types

ogmiosProviderTests :: TestTree
ogmiosProviderTests =
  testGroup
    "Ogmios: proposals that change parameters"
    [ testCase "One parameter" $
        updates (object ["stakePoolRetirementEpochBound" .= (20 :: Int)])
          @?= Right [Ledger.emptyPParamsUpdate & Ledger.ppuEMaxL .~ Ledger.SJust (Ledger.EpochInterval 20)]
    , testCase "The prices of scripts" $
        updates (object ["scriptExecutionPrices" .= object ["memory" .= t "1/2", "cpu" .= t "1/4"]])
          @?= Right [Ledger.emptyPParamsUpdate & Ledger.ppuPricesL .~ Ledger.SJust (Ledger.Prices {Ledger.prMem = fromJust (Ledger.boundRational 0.5), Ledger.prSteps = fromJust (Ledger.boundRational 0.25)})]
    , testCase "None" $
        updates (object []) @?= Right [Ledger.emptyPParamsUpdate]
    ]
 where
  t = id @Text
  updates params = map update <$> ogmiosProposalsFromJSON (toJSON [proposal params])
  update state = case propProcGovAction $ gasProposalProcedure state of
    ParameterChange _ u _ -> u
    _anyOther -> error "Expected a change of parameters"

  proposal :: Value -> Value
  proposal params =
    object
      [ "proposal" .= object ["transaction" .= object ["id" .= t "4293386fef391299c9886dc0ef3e8676cbdbc2c9f2773507f1f838e00043a189"], "index" .= (0 :: Int)]
      , "deposit" .= object ["ada" .= object ["lovelace" .= (100_000_000_000 :: Int)]]
      , "returnAccount" .= t "stake_test1upx0fuqcjqs4h5vp687d8j2cng4y5wkmelc6wzm5szq04qsm5d0l6"
      , "metadata" .= object ["url" .= t "https://example.com", "hash" .= t "b034c17cf9eef7e2d38fff1ec8956c3a3c9fece616e1ce03df5860fee81adb1e"]
      , "action" .= object ["type" .= t "protocolParametersUpdate", "ancestor" .= (Nothing :: Maybe Int), "guardrails" .= (Nothing :: Maybe Int), "parameters" .= params]
      , "since" .= object ["epoch" .= (1 :: Int)]
      , "until" .= object ["epoch" .= (9 :: Int)]
      , "votes" .= ([] :: [Int])
      ]
