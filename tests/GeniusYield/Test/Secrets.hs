-- | Secrets must not end up in error messages, which are often logged.
module GeniusYield.Test.Secrets (
  secretsTests,
) where

import Blockfrost.Client (Project (projectEnv))
import Control.Exception (ErrorCall, evaluate, toException, try)
import Data.Aeson (eitherDecodeStrict)
import Data.List (isInfixOf)
import Network.HTTP.Client qualified as HttpClient
import Servant.Client (ClientError (ConnectionError))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase)

import GeniusYield.GYConfig (GYCoreProviderInfo)
import GeniusYield.Providers.Blockfrost (networkIdToProjectCustom)
import GeniusYield.Providers.Common (hideHostClientError, silenceHeadersClientError)
import GeniusYield.Types

secretsTests :: TestTree
secretsTests =
  testGroup
    "Secrets"
    [ testCase "The API key is left out when the connection fails" $
        hides "my-api-key" . show . silenceHeadersClientError . ConnectionError . toException $
          HttpClient.HttpExceptionRequest
            HttpClient.defaultRequest {HttpClient.requestHeaders = [("project_id", "my-api-key")]}
            HttpClient.ConnectionTimeout
    , testCase "The address is left out when the host can not be looked up" $
        hides "my-api-key" . show . hideHostClientError . ConnectionError . toException $
          HttpClient.HttpExceptionRequest
            HttpClient.defaultRequest {HttpClient.host = "my-api-key.example.com", HttpClient.path = "/my-api-key/api/v0/genesis"}
            (HttpClient.ConnectionFailure . toException $ userError "getAddrInfo: host name: my-api-key.example.com")
    , testCase "The address of a service with the Blockfrost API is left out of the config" $
        case eitherDecodeStrict @GYCoreProviderInfo "{\"blockfrostUrl\": \"https://my-api-key.example.com\"}" of
          Left err -> assertFailure err
          Right cfg -> hides "my-api-key" $ show cfg
    , testCase "The address of a service with the Blockfrost API is left out when it is not valid" $ do
        result <- try . evaluate $ projectEnv (networkIdToProjectCustom "https://example.com?apikey=my-api-key" "")
        case result of
          Left err -> hides "my-api-key" $ show @ErrorCall err
          Right _ -> assertFailure "Expected an error"
    , testCase "A signing key that is not hexadecimal" $
        either (hides secret) (const parsed) $
          signingKeyFromRawBytesHex @'GYKeyRolePayment "5ac75cb3435ef38c5bf15d11469b301b13729deb9595133a608fc0881fcec29x"
    , testCase "A signing key that is too short" $
        either (hides secret) (const parsed) $
          signingKeyFromRawBytesHex @'GYKeyRolePayment "5ac75cb3435ef38c5bf15d11469b301b13729deb9595133a608fc0881fcec2"
    , testCase "An extended signing key that is too short" $
        either (hides secret) (const parsed) $
          extendedSigningKeyFromRawBytesHex @'GYKeyRolePayment "5ac75cb3435ef38c5bf15d11469b301b13729deb9595133a608fc0881fcec2"
    ]
 where
  secret = "5ac75c"

  parsed = assertFailure "Expected an error"

  hides :: String -> String -> Assertion
  hides s message = assertBool message $ not $ s `isInfixOf` message
