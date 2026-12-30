module Main (main) where

import Cardano.Api qualified as Api
import Control.Monad (filterM)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (
  assertEqual,
  testCase,
  (@=?),
 )

import GeniusYield.Examples.Gift
import GeniusYield.GYConfig (GYCoreConfig, coreConfigIO)
import GeniusYield.Imports
import GeniusYield.Test.Blueprint (blueprintTests)
import GeniusYield.Test.CoinSelection (coinSelectionTests)
import GeniusYield.Test.Config (configTests)
import GeniusYield.Test.GYTxBody (gyTxBodyTests)
import GeniusYield.Test.GYTxOutRefCbor (gyTxOutRefCborTests)
import GeniusYield.Test.GYTxSkeleton (gyTxSkeletonTests)
import GeniusYield.Test.Hydra (hydraTests)
import GeniusYield.Test.NestedTxs (nestedTxsTests)
import GeniusYield.Test.Providers (providersOnlineTests, providersTests)
import GeniusYield.Test.Secrets (secretsTests)
import GeniusYield.Test.SimpleScript (simpleScriptTests)
import GeniusYield.Test.SlotConfig (slotConversionTests)
import GeniusYield.Test.Stake (stakeTests)
import GeniusYield.Test.TxBuilder (txBuilderTests)
import GeniusYield.Test.Wallet (walletTests)
import GeniusYield.Types

-------------------------------------------------------------------------------
-- main
-------------------------------------------------------------------------------

main :: IO ()
main = do
  configs <- loadProviderConfigs
  onlineTests <- case configs of
    [] -> [] <$ putStrLn "Skipping tests that query live providers: config files or test wallet key missing."
    config : _ -> pure [stakeTests config, providersOnlineTests configs]
  hasHydraConfig <- and <$> traverse doesFileExist ["secrets/hydra-config.json", "secrets/hydra-alice.skey"]
  rootDir <- findPackageRoot
  defaultMain $
    testGroup "atlas" $
      [ testGroup
          "serializeToRawBytes"
          [ goldenVsString "serialized-v1" (rootDir </> "fixtures" </> "script-v1.cbor") $ do
              return $ LBS.fromStrict $ Api.serialiseToRawBytes simpleScriptAPIv1
          , goldenVsString "serialized-v2" (rootDir </> "fixtures" </> "script-v2.cbor") $ do
              return $ LBS.fromStrict $ Api.serialiseToRawBytes simpleScriptAPIv2
          , testCase "Encoding is the same" $ do
              v1 <- BS.readFile $ rootDir </> "fixtures" </> "script-v1.cbor"
              v2 <- BS.readFile $ rootDir </> "fixtures" </> "script-v2.cbor"
              assertEqual "v1==v2" v1 v2
          ]
      , testGroup
          "textEnvelope"
          [ goldenVsString "serialized-v1" (rootDir </> "fixtures" </> "script-env-v1.json") $ do
              return $ Api.textEnvelopeToJSON Nothing simpleScriptAPIv1
          , goldenVsString "serialized-v2" (rootDir </> "fixtures" </> "script-env-v2.json") $ do
              return $ Api.textEnvelopeToJSON Nothing simpleScriptAPIv2
          , testCase "correctly read script" $ do
              envelopeContents <- BS.readFile $ rootDir </> "fixtures" </> "script-env-v2.json"
              let envelopeContentsParsed = readScript' @'PlutusV2 envelopeContents
              pure giftValidatorV2 @=? envelopeContentsParsed
          , -- we can deserialize v1 as v1.
            testCase "deserialize v1" $ do
              e <- Api.readFileTextEnvelope (Api.File $ rootDir </> "fixtures" </> "script-env-v1.json")
              Right simpleScriptAPIv1 @=? first show e
          , testCase "deserialize v1" $ do
              e <- Api.readFileTextEnvelope (Api.File $ rootDir </> "fixtures" </> "script-env-v1.json")

              let expected :: Either String (Api.PlutusScript Api.PlutusScriptV2)
                  expected = Left "(TextEnvelopeTypeError [TextEnvelopeType \"PlutusScriptV2\"] (TextEnvelopeType \"PlutusScriptV1\"))"

              expected @=? first (dropWhile (/= '(') . show) e
          ]
      , blueprintTests
      , slotConversionTests
      , coinSelectionTests
      , walletTests
      , gyTxBodyTests
      , configTests
      , gyTxSkeletonTests
      , gyTxOutRefCborTests
      , simpleScriptTests configs
      , providersTests
      , txBuilderTests
      , nestedTxsTests
      , secretsTests
      ]
        <> onlineTests
        <> [hydraTests | hasHydraConfig]

-------------------------------------------------------------------------------
-- simple script
-------------------------------------------------------------------------------

simpleScriptAPIv1 :: Api.PlutusScript Api.PlutusScriptV1
simpleScriptAPIv1 = validatorToApi giftValidatorV1

simpleScriptAPIv2 :: Api.PlutusScript Api.PlutusScriptV2
simpleScriptAPIv2 = validatorToApi giftValidatorV2

-------------------------------------------------------------------------------
-- utilities
-------------------------------------------------------------------------------

{- | Configs for live providers on preprod, or none without the key of the test wallet. At least one config is needed.
UTxO-RPC is not among them, because it has no stake pools, proposals or stake addresses.
-}
loadProviderConfigs :: IO [GYCoreConfig]
loadProviderConfigs = do
  hasWallet <- doesFileExist "preprod-submit-test-wallet.skey"
  if hasWallet then traverse coreConfigIO =<< filterM doesFileExist ["blockfrost-config.json", "ogmios-config.json"] else pure []

{- | Useful when tests are run with @cabal run@ from the root of the project,
not the package.
-}
findPackageRoot :: IO FilePath
findPackageRoot = do
  here <- doesFileExist "atlas-cardano.cabal"
  if here
    then return "."
    else fail "Cannot find package root"
