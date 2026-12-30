module GeniusYield.Test.Config (
  configTests,
) where

import Data.Aeson (eitherDecodeStrict)
import Data.List (isInfixOf)
import System.FilePath

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

import GeniusYield.GYConfig

-- | These tests check that we can parse configs
configTests :: TestTree
configTests =
  testGroup
    "Config"
    [ testCase "core-local" $ testParseResult isNodeKupo "core-local.json"
    , testCase "core-blockfrost" $ testParseResult isBlockfrost "core-blockfrost.json"
    , testCase "core-blockfrost without a key" $ testParseResult isBlockfrost "core-blockfrost-no-key.json"
    , testCase "core-blockfrost-custom" $ testParseResult isBlockfrost "core-blockfrost-custom.json"
    , testCase "core-hydra" $ testParseResult (\case GYCoreLayer2ProviderInfo (GYHydraNodeKupo "http://localhost:4001" "http://localhost:1442" GYOgmiosKupo {}) -> True; _ -> False) "core-hydra.json"
    , testCase "core-utxorpc" $ testParseResult isUtxoRpc "core-utxorpc.json"
    , testCase "A config for the hosted Blockfrost service says what to use instead" $
        case eitherDecodeStrict @GYCoreProviderInfo "{\"blockfrostKey\": \"QED\"}" of
          Left err -> assertBool err $ "\"blockfrostUrl\"" `isInfixOf` err
          Right _ -> assertFailure "Expected the config to be rejected"
    , testCase "A config for Maestro says that it is gone" $
        case eitherDecodeStrict @GYCoreProviderInfo "{\"maestroToken\": \"QED\", \"turboSubmit\": false}" of
          Left err -> assertBool err $ "has shut down" `isInfixOf` err
          Right _ -> assertFailure "Expected the config to be rejected"
    ]

testParseResult :: (GYCoreProviderInfo -> Bool) -> FilePath -> IO ()
testParseResult expectation filePath =
  coreProviderIO (mockConfigDir </> filePath) >>= assertBool "parses as expected" . expectation

mockConfigDir :: FilePath
mockConfigDir = "tests/mock-configs"
