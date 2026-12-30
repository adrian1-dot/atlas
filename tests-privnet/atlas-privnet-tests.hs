{- |
Module      : Main
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module Main (main) where

import GeniusYield.CardanoApi.EraHistory
import GeniusYield.Imports
import GeniusYield.Providers.Node (nodeCommitteeMembersState)
import GeniusYield.Test.Privnet.Blueprint qualified
import GeniusYield.Test.Privnet.Committee qualified
import GeniusYield.Test.Privnet.Ctx
import GeniusYield.Test.Privnet.DRep qualified
import GeniusYield.Test.Privnet.Dijkstra qualified
import GeniusYield.Test.Privnet.Examples qualified
import GeniusYield.Test.Privnet.FeeTracking qualified
import GeniusYield.Test.Privnet.Gov qualified
import GeniusYield.Test.Privnet.NestedTxs (nestedTxsTests)
import GeniusYield.Test.Privnet.PlutusV4 (plutusV4Tests)
import GeniusYield.Test.Privnet.PlutusVersions
import GeniusYield.Test.Privnet.RefInput qualified
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Test.Privnet.SimpleScripts qualified
import GeniusYield.Test.Privnet.Stake qualified
import GeniusYield.Test.Privnet.StakePool qualified
import GeniusYield.TxBuilder
import GeniusYield.Types
import System.Environment (lookupEnv)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCaseSteps)

{- | The network is in the Conway era, or past the Dijkstra hard fork if the environment variable @PRIVNET_ERA@ is
@dijkstra@.
-}
main :: IO ()
main = do
  (networkEra, testnetOptions) <-
    lookupEnv "PRIVNET_ERA" >>= \case
      Nothing -> pure (GYConway, cardanoDefaultTestnetOptionsConway)
      Just "conway" -> pure (GYConway, cardanoDefaultTestnetOptionsConway)
      Just "dijkstra" -> pure (GYDijkstra, cardanoDefaultTestnetOptionsDijkstra)
      Just other -> fail $ "PRIVNET_ERA must be conway or dijkstra, but it is " <> other
  withPrivnet testnetOptions $ \setup ->
    defaultMain
      $ testGroup
        "atlas-privnet-tests"
      $ [ testCaseSteps "Balances" $ \info -> withSetup info setup $ \ctx -> do
            forM_
              (zip [(1 :: Integer) ..] (ctxUserF ctx : ctxUsers ctx))
              ( \(i, ctxUser) -> do
                  userIutxos <- gyQueryUtxosAtAddress (ctxProviders ctx) (userAddr ctxUser) Nothing
                  info $
                    unlines $
                      printf "User%s:" (if i == 1 then "F" else show i)
                        : [ printf "%s: %s" (utxoRef utxo) (utxoValue utxo)
                          | utxo <- utxosToList userIutxos
                          ]
              )
        , testCaseSteps "SlotConfig" $ \info -> withSetup info setup $ \ctx -> do
            slot <- ctxSlotOfCurrentBlock ctx
            info $ printf "Slot %s" slot

            sc <- ctxSlotConfig ctx
            info $ show sc
        , testCaseSteps "GetParameters" $ \info -> withSetup info setup $ \ctx -> do
            ss <- ctxRunQuery ctx systemStart
            info $ printf "System start: %s" (show ss)

            sp <- ctxRunQuery ctx stakePools
            info $ printf "Stake pools: %s" (show sp)

            eh <- ctxRunQuery ctx eraHistory
            info $ showEraSummaries eh

            pp <- ctxRunQuery ctx protocolParams
            info $ printf "Protocol parameters: %s" (show pp)
        , testCaseSteps "Committee state" $ \info -> withSetup info setup $ \ctx -> do
            cs <- nodeCommitteeMembersState (ctxInfo ctx)
            info $ "Committee members state: " <> show cs <> "\n"
            info $ "Committee as present in Ctx: " <> show (ctxCommittee ctx) <> "\n"
        , GeniusYield.Test.Privnet.Blueprint.blueprintTests setup
        , GeniusYield.Test.Privnet.Examples.tests setup
        , GeniusYield.Test.Privnet.Stake.stakeKeyTests setup
        , GeniusYield.Test.Privnet.Stake.stakeValidatorTests setup
        , GeniusYield.Test.Privnet.SimpleScripts.simpleScriptsTests setup
        , GeniusYield.Test.Privnet.DRep.drepTests setup
        , GeniusYield.Test.Privnet.StakePool.stakePoolTests setup
        , GeniusYield.Test.Privnet.FeeTracking.feeTrackingTests setup
        , GeniusYield.Test.Privnet.RefInput.refInputTests setup
        , GeniusYield.Test.Privnet.Committee.committeeTests setup
        , GeniusYield.Test.Privnet.Gov.govTests setup
        , GeniusYield.Test.Privnet.Dijkstra.dijkstraTests networkEra setup
        , GeniusYield.Test.Privnet.PlutusVersions.plutusVersionsTests networkEra setup
        ]
        <> (if networkEra == GYDijkstra then [nestedTxsTests setup, plutusV4Tests setup] else [])
