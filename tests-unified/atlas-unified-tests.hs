module Main (
  main,
) where

import System.Environment (lookupEnv)
import Test.Tasty (
  TestTree,
  defaultMain,
  testGroup,
 )

import GeniusYield.Test.Privnet.Setup

import GeniusYield.Test.Unified.BetRef.Combined
import GeniusYield.Test.Unified.BetRef.Operations
import GeniusYield.Test.Unified.BetRef.PlaceBet
import GeniusYield.Test.Unified.BetRef.TakePot
import GeniusYield.Types

{- | The network is in the Conway era, or past the Dijkstra hard fork if the environment variable @PRIVNET_ERA@ is
@dijkstra@. The transactions with a bet have the format of that era.
-}
main :: IO ()
main =
  lookupEnv "PRIVNET_ERA" >>= \case
    Nothing -> conway
    Just "conway" -> conway
    Just "dijkstra" ->
      withPrivnet cardanoDefaultTestnetOptionsDijkstra $ \setup ->
        defaultMain $
          testGroup
            "BetRef"
            [ bets "Plutus V3" (betRefV3 GYDijkstra) setup
            , bets "Plutus V4" betRefV4 setup
            , combinedTests setup
            ]
    Just other -> fail $ "PRIVNET_ERA must be conway or dijkstra, but it is " <> other
 where
  conway =
    withPrivnet cardanoDefaultTestnetOptionsConway $ \setup ->
      defaultMain $
        testGroup
          "BetRef"
          [ bets "Plutus V2" betRefV2 setup
          , bets "Plutus V3" (betRefV3 GYConway) setup
          ]

  bets :: VersionIsGreaterOrEqual v v => String -> BetRef v -> Setup -> TestTree
  bets name betRef setup = testGroup name [placeBetTests betRef setup, takeBetPotTests betRef setup]
