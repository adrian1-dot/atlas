module GeniusYield.Test.Config (
  configTests,
) where

import Blockfrost.Client (Env (CustomURL), Project (projectEnv))
import Data.Aeson (eitherDecodeStrict)
import Data.Foldable (for_)
import Data.List (isInfixOf)
import System.FilePath

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import GeniusYield.GYConfig
import GeniusYield.Providers.Blockfrost (networkIdToProjectCustom)

-- | These tests check that we can parse configs
configTests :: TestTree
configTests =
  testGroup
    "Config"
    [ testCase "core-local" $ testParseResult isNodeKupo "core-local.json"
    , testCase "core-blockfrost" $ testParseResult isBlockfrost "core-blockfrost.json"
    , testCase "core-blockfrost without a key" $ testParseResult isBlockfrost "core-blockfrost-no-key.json"
    , testCase "core-blockfrost with blockfrostKey" $
        case eitherDecodeStrict @GYCoreProviderInfo "{\"blockfrostUrl\": \"http://localhost:3000\", \"blockfrostKey\": \"QED\"}" of
          Right (GYCoreLayer1ProviderInfo (GYBlockfrostCustom url key)) -> (url, key) @?= (Confidential "http://localhost:3000", Just $ Confidential "QED")
          other -> assertFailure $ "Unexpected result: " <> show other
    , testCase "The address of a service with the Blockfrost API may end in /api/v0" $
        for_ ["http://localhost:3000", "http://localhost:3000/", "http://localhost:3000/api/v0", " http://localhost:3000/api/v0/ "] $ \url ->
          projectEnv (networkIdToProjectCustom url "") @?= CustomURL "http://localhost:3000"
    , testCase "core-hydra" $ testParseResult (\case GYCoreLayer2ProviderInfo (GYHydraNodeKupo "http://localhost:4001" "http://localhost:1442" GYOgmiosKupo {}) -> True; _ -> False) "core-hydra.json"
    , testCase "core-utxorpc" $ testParseResult isUtxoRpc "core-utxorpc.json"
    , testCase "A config for the hosted Blockfrost service says what to use instead" $
        case eitherDecodeStrict @GYCoreProviderInfo "{\"blockfrostKey\": \"QED\"}" of
          Left err -> assertBool err $ "\"blockfrostUrl\"" `isInfixOf` err
          Right _ -> assertFailure "Expected the config to be rejected"
    , testCase "Keys of removed providers next to another provider are ignored" $
        case eitherDecodeStrict @GYCoreProviderInfo "{\"ogmiosUrl\": \"a\", \"kupoUrl\": \"b\", \"maestroToken\": \"QED\", \"blockfrostKey\": \"QED\"}" of
          Right cfg -> assertBool "It is a different provider" $ isOgmiosKupo cfg
          Left err -> assertFailure err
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
