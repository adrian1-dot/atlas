module GeniusYield.Test.Wallet (
  walletTests,
) where

import Data.Text qualified as Text
import GeniusYield.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

walletTests :: TestTree
walletTests =
  testGroup
    "Wallet"
    [ testCase "Signing keys from a mnemonic belong to its address" $ do
        -- The address is derived by @cardano-addresses@, the signing keys are converted to @cardano-api@'s type.
        let mnemonic = replicate 23 "test" <> [Text.pack "sauce"]
        keys <- either fail pure $ walletKeysFromMnemonic mnemonic
        let paymentKeyHash' = extendedVerificationKeyHash $ getExtendedVerificationKey $ walletKeysToExtendedPaymentSigningKey keys
            stakeKeyHash' = extendedVerificationKeyHash $ getExtendedVerificationKey $ walletKeysToExtendedStakeSigningKey keys
        walletKeysToAddress keys GYTestnetPreprod
          @?= addressFromCredential GYTestnetPreprod (GYCredentialByKey paymentKeyHash') (Just $ GYCredentialByKey stakeKeyHash')
    ]
