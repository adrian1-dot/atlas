module GeniusYield.Test.Providers.Blockfrost (
  blockfrostProviderTests,
) where

import Blockfrost.Client qualified as Blockfrost
import Cardano.Ledger.Api qualified as Api (ppCostModelsL, ppMaxBlockExUnitsL, ppMaxTxExUnitsL)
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
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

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
            pp ^. Ledger.ppTxFeePerByteL @?= Ledger.CoinPerByte (Ledger.CompactCoin 44)
            pp ^. Ledger.ppTxFeeFixedL @?= Ledger.Coin 155_381
            pp ^. Api.ppMaxTxExUnitsL @?= Ledger.ExUnits {Ledger.exUnitsMem = 16_500_000, Ledger.exUnitsSteps = 10_000_000_000}
            pp ^. Api.ppMaxBlockExUnitsL @?= Ledger.ExUnits {Ledger.exUnitsMem = 72_000_000, Ledger.exUnitsSteps = 20_000_000_000}
            costModels pp @?= costModelsOf [minBound .. maxBound] params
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
    , testCase "Of a service that does not have the cost model for Plutus V4" $
        fromService
          >>= isConway . \params ->
            params {Blockfrost._protocolParamsCostModelsRaw = Blockfrost.CostModelsRaw $ Map.delete Blockfrost.PlutusV4 $ Blockfrost.unCostModelsRaw $ Blockfrost._protocolParamsCostModelsRaw params}
    , testCase "Before the hard fork" $
        fromService >>= isConway . \params -> params {Blockfrost._protocolParamsProtocolMajorVer = 11}
    ]
 where
  -- What Iagon Insight returned for the Preview network, without the names in the deprecated cost models.
  fromService :: IO Blockfrost.ProtocolParams
  fromService = eitherDecodeFileStrict "tests/blockfrost-params-dijkstra.json" >>= either assertFailure pure

  rational :: Ledger.BoundedRational r => Rational -> r
  rational = fromJust . Ledger.boundRational

  costModels pp = Ledger.getCostModelParams <$> Ledger.costModelsValid (pp ^. Api.ppCostModelsL)

  costModelsOf languages params =
    Map.fromList
      [ (language, fromInteger <$> model)
      | language <- languages
      , (name, model) <- Map.toList $ Blockfrost.unCostModelsRaw $ Blockfrost._protocolParamsCostModelsRaw params
      , show name == show language
      ]

  isConway params = case protocolParamsFromBlockfrost params of
    ConwayProtocolParameters pp -> do
      pp ^. Ledger.ppProtocolVersionL @?= Ledger.ProtVer (fromJust $ Ledger.mkVersion $ Blockfrost._protocolParamsProtocolMajorVer params) 0
      pp ^. Api.ppMaxTxExUnitsL @?= Ledger.ExUnits {Ledger.exUnitsMem = 16_500_000, Ledger.exUnitsSteps = 10_000_000_000}
      costModels pp @?= costModelsOf [Ledger.PlutusV1, Ledger.PlutusV2, Ledger.PlutusV3] params
    DijkstraProtocolParameters _ -> assertFailure "These are Dijkstra parameters"
