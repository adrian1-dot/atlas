module GeniusYield.Test.Providers.Blockfrost (
  blockfrostProviderTests,
) where

import Blockfrost.Client qualified as Blockfrost
import Cardano.Ledger.Api qualified as Api (ppCostModelsL)
import Cardano.Ledger.BaseTypes qualified as Ledger
import Cardano.Ledger.Coin qualified as Ledger
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.Dijkstra.PParams
import Cardano.Ledger.Plutus qualified as Ledger
import Cardano.Slotting.Slot (SlotInterval (..))
import Control.Lens ((^.))
import Data.Aeson (eitherDecodeFileStrict)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import GeniusYield.Providers.Blockfrost (protocolParamsFromBlockfrost)
import GeniusYield.Types.ProtocolParameters

blockfrostProviderTests :: TestTree
blockfrostProviderTests =
  testGroup
    "Blockfrost: protocol parameters"
    [ testCase "Of a network in the Dijkstra era" $
        fromService >>= \params -> case protocolParamsFromBlockfrost params of
          ConwayProtocolParameters _ -> assertFailure "These are Conway parameters"
          DijkstraProtocolParameters pp -> do
            pp ^. Ledger.ppProtocolVersionL @?= Ledger.ProtVer (Ledger.natVersion @12) 0
            pp ^. ppMaxRefScriptSizePerBlockL @?= 1_048_576
            pp ^. ppMaxRefScriptSizePerTxL @?= 204_800
            pp ^. ppRefScriptCostStrideL @?= fromJust (Ledger.nonZero 25_600)
            pp ^. ppRefScriptCostMultiplierL @?= rational 1.2
            pp ^. ppMaxPledgeLeverageL @?= Ledger.MaxPledgeLeverage Ledger.SNothing
            pp ^. ppMinPoolMarginL @?= rational 0
            pp ^. ppLeiosAnnouncementPeriodLengthL @?= Ledger.Milliseconds32 1_000
            pp ^. ppLeiosVotePeriodLengthL @?= Ledger.Milliseconds32 4_000
            pp ^. ppLeiosDiffusionPeriodLengthL @?= Ledger.Milliseconds32 7_000
            pp ^. ppLeiosCommitteeSizeL @?= 600
            pp ^. ppLeiosQuorumStakeThresholdL @?= rational 0.75
            pp ^. ppMaxEndorserBlockReferencesSizeL @?= 40_000
            pp ^. ppMaxEndorserBlockTxsSizeL @?= 260_000
            pp ^. ppMaxEndorserBlockExUnitsL @?= Ledger.OrdExUnits (Ledger.ExUnits {Ledger.exUnitsMem = 720_000_000, Ledger.exUnitsSteps = 200_000_000_000})
            pp ^. ppMaxRefScriptSizePerEndorserBlockL @?= 4_000_000
            pp ^. ppPerasMinCandidateBlockAgeL @?= SlotInterval 90
            pp ^. ppPerasHealingFactorL @?= rational 0.5
            pp ^. ppPerasCertBoostL @?= 15
            pp ^. ppPerasTargetCommitteeSizeL @?= 800
            pp ^. ppPerasBootstrapRoundL @?= Ledger.SNothing
            pp ^. ppPerasQuorumThresholdSafetyMarginL @?= rational 0.05
            pp ^. ppRefInputsCostPerMultiAssetByteL @?= Ledger.CoinPerByte (Ledger.CompactCoin 0)
            pp ^. ppRefInputsCostPerDatumByteL @?= Ledger.CoinPerByte (Ledger.CompactCoin 0)
            assertBool "There is no cost model for Plutus V4" $ Map.member Ledger.PlutusV4 $ Ledger.costModelsValid $ pp ^. Api.ppCostModelsL
    , testCase "Those that are null or equal on Preview" $ do
        params <- fromService
        let changed =
              params
                { Blockfrost._protocolParamsMaxPledgeLeverage = Just 12.5
                , Blockfrost._protocolParamsPerasBootstrapRound = Just 100
                , Blockfrost._protocolParamsRefInputsCostPerMultiAssetByte = Just 1
                , Blockfrost._protocolParamsRefInputsCostPerDatumByte = Just 2
                }
        case protocolParamsFromBlockfrost changed of
          ConwayProtocolParameters _ -> assertFailure "These are Conway parameters"
          DijkstraProtocolParameters pp -> do
            pp ^. ppMaxPledgeLeverageL @?= Ledger.MaxPledgeLeverage (Ledger.SJust $ rational 12.5)
            pp ^. ppPerasBootstrapRoundL @?= Ledger.SJust 100
            pp ^. ppRefInputsCostPerMultiAssetByteL @?= Ledger.CoinPerByte (Ledger.CompactCoin 1)
            pp ^. ppRefInputsCostPerDatumByteL @?= Ledger.CoinPerByte (Ledger.CompactCoin 2)
    , testCase "Of a service that does not have the new ones" $
        fromService >>= isConway . \params -> params {Blockfrost._protocolParamsRefScriptCostStride = Nothing}
    , testCase "Before the hard fork" $
        fromService >>= isConway . \params -> params {Blockfrost._protocolParamsProtocolMajorVer = 11}
    ]
 where
  -- What Iagon Insight returned for the Preview network, without the names in the deprecated cost models.
  fromService :: IO Blockfrost.ProtocolParams
  fromService = eitherDecodeFileStrict "tests/blockfrost-params-dijkstra.json" >>= either assertFailure pure

  rational :: Ledger.BoundedRational r => Rational -> r
  rational = fromJust . Ledger.boundRational

  isConway params = case protocolParamsFromBlockfrost params of
    ConwayProtocolParameters _ -> pure ()
    DijkstraProtocolParameters _ -> assertFailure "These are Dijkstra parameters"
