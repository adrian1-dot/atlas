-- | Secrets must not end up in error messages, which are often logged.
module GeniusYield.Test.Secrets (
  secretsTests,
) where

import Control.Exception (toException)
import Data.Aeson (eitherDecodeStrict)
import Data.List (isInfixOf)
import Network.HTTP.Client qualified as HttpClient
import Servant.Client (ClientError (ConnectionError))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase)

import GeniusYield.GYConfig (GYCoreProviderInfo)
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
    , testCase "The host is left out when it can not be looked up" $
        hides "my-api-key" . show . hideHostClientError . ConnectionError . toException $
          HttpClient.HttpExceptionRequest
            HttpClient.defaultRequest {HttpClient.host = "my-api-key.example.com"}
            (HttpClient.ConnectionFailure . toException $ userError "getAddrInfo: host name: my-api-key.example.com")
    , testCase "The address of a service with the Blockfrost API is left out of the config" $
        case eitherDecodeStrict @GYCoreProviderInfo "{\"blockfrostUrl\": \"https://my-api-key.example.com\"}" of
          Left err -> assertFailure err
          Right cfg -> hides "my-api-key" $ show cfg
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
