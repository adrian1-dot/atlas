module GeniusYield.Test.Providers (
  providersOnlineTests,
  providersTests,
) where

import Test.Tasty (TestTree, testGroup)

import GeniusYield.GYConfig (GYCoreConfig)
import GeniusYield.Test.Providers.Blockfrost (blockfrostProviderTests)
import GeniusYield.Test.Providers.Hydra (hydraProviderTests)
import GeniusYield.Test.Providers.Mashup (providersMashupTests)
import GeniusYield.Test.Providers.Ogmios (ogmiosProviderTests)
import GeniusYield.Test.Providers.UtxoRpc (utxoRpcProviderTests)

-- | Provider tests that need no network access.
providersTests :: TestTree
providersTests = testGroup "Providers" [utxoRpcProviderTests, ogmiosProviderTests, blockfrostProviderTests, hydraProviderTests]

-- | Provider tests that query live providers.
providersOnlineTests :: [GYCoreConfig] -> TestTree
providersOnlineTests configs = testGroup "Providers Online" [providersMashupTests configs]
