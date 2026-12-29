module GeniusYield.Test.GYTxBody (
  gyTxBodyTests,
  mockTxId,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes (Version, boundRational, natVersion)
import Cardano.Ledger.Coin (compactCoinOrError)
import Control.Lens ((&), (.~))
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Maybe (fromJust)
import Data.Set qualified as Set (empty)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Numeric.Natural (Natural)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (
  Assertion,
  assertBool,
  assertFailure,
  testCase,
  (@?=),
 )

import GeniusYield.TxBuilder.Common (maximumRequiredCollateralLovelace)
import GeniusYield.Types.Address (
  GYAddress,
  addressToPubKeyHash,
  unsafeAddressFromText,
 )
import GeniusYield.Types.BuildScript
import GeniusYield.Types.PaymentKeyHash (GYPaymentKeyHash)
import GeniusYield.Types.PlutusVersion (PlutusVersion (..))
import GeniusYield.Types.PubKeyHash (AsPubKeyHash (fromPubKeyHash))
import GeniusYield.Types.Redeemer (unitRedeemer)
import GeniusYield.Types.Script
import GeniusYield.Types.SlotConfig (
  gyscSystemStart,
  simpleSlotConfig,
 )
import GeniusYield.Types.Tx (GYTxId, txFromCBOR, txToCBOR)
import GeniusYield.Types.TxBody (getTxBody, txBodyFee, unsignedTx)
import GeniusYield.Types.TxIn (GYTxInWitness (GYTxInWitnessScript))
import GeniusYield.Types.TxOut (
  GYTxOut (..),
  mkGYTxOutNoDatum,
 )
import GeniusYield.Types.TxOutRef (
  GYTxOutRef,
  txOutRefFromTuple,
 )
import GeniusYield.Types.UTxO (
  GYOutDatum (GYOutDatumNone),
  GYUTxO (..),
  GYUTxOs,
  utxosFromList,
 )
import GeniusYield.Types.Value (
  GYAssetClass (..),
  GYTokenName,
  GYValue,
  valueFromList,
  valueFromLovelace,
  valueSingleton,
 )

import Data.Default (Default (..))
import GeniusYield.Providers.Common (mainnetEraHist)
import GeniusYield.Transaction (
  GYBuildTxEnv (..),
  GYCoinSelectionStrategy (..),
  balanceTxStep,
  buildUnsignedTxBody,
 )
import GeniusYield.Transaction.Common (
  GYBalancingError (..),
  GYBuildTxError (..),
  GYTxExtraConfiguration (..),
  adjustTxOut,
  minimumUTxO,
  utxoToTxInDetailed,
 )
import GeniusYield.Types.ProtocolParameters (ApiProtocolParameters)

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

gyTxBodyTests :: TestTree
gyTxBodyTests =
  testGroup
    "GYTxBody"
    [ testGroup "AdjustTx" adjustTxTests
    , testGroup "BalanceTxStep" balanceTxStepTests
    , testGroup "Transaction format" transactionFormatTests
    , testGroup "Plutus V4" plutusV4Tests
    , testCase "Maximum required collateral" $
        -- 150% of the highest fee: 44 * 16384 + 155381 for the size, 807800 for the memory and 721000 for the steps.
        maximumRequiredCollateralLovelace feeProtocolParams 0 @?= 3_607_616
    ]

adjustTxTests :: [TestTree]
adjustTxTests =
  [ testCase "No adjust needed" $
      10_000_000 `lovelacesAdjustedShouldEqual` 10_000_000
  , testCase "Few ADA" $
      2_000_000 `lovelacesAdjustedShouldEqual` 2_000_000
  , testCase "Very Few ADA" $
      100_000 `lovelacesAdjustedShouldEqual` 969_750
  , testCase "ADA and Assets" $ do
      let val =
            valueFromList
              [ (GYLovelace, 10_000_000)
              , (mockAsset "A", 100)
              , (mockAsset "B", 200)
              ]
      val `adjustedShouldEqual` val
  , testCase "Few ADA and Assets" $ do
      let val =
            valueFromList
              [ (GYLovelace, 2_000_000)
              , (mockAsset "A", 100)
              , (mockAsset "B", 200)
              ]
      val `adjustedShouldEqual` val
  , testCase "Very Few ADA and Assets" $ do
      let val =
            valueFromList
              [ (GYLovelace, 100_000)
              , (mockAsset "A", 100)
              , (mockAsset "B", 200)
              ]
      val `adjustedShouldEqual` (val <> valueFromLovelace 1_046_460)
  , testCase "Very Few ADA and a lot of Assets" $ do
      let val =
            valueFromList
              [ (GYLovelace, 100_000)
              , (mockAsset "A", 1000)
              , (mockAsset "B", 2000)
              , (mockAsset "C", 3000)
              , (mockAsset "D", 4000)
              , (mockAsset "E", 5000)
              , (mockAsset "F", 6000)
              , (mockAsset "G", 7000)
              , (mockAsset "H", 8000)
              ]
      val `adjustedShouldEqual` (val <> valueFromLovelace 1_184_380)
  ]
 where
  mockAdjust :: GYTxOut v -> GYTxOut v
  mockAdjust = adjustTxOut mockMinimumUTxO

  mockMinimumUTxO :: GYTxOut v -> Natural
  mockMinimumUTxO = minimumUTxO mockProtocolParams

  lovelacesAdjustedShouldEqual :: Integer -> Integer -> Assertion
  lovelacesAdjustedShouldEqual n m =
    mockAdjust (mockTxOutFromLovelace n) @?= mockTxOutFromLovelace m

  adjustedShouldEqual :: GYValue -> GYValue -> Assertion
  adjustedShouldEqual v1 v2 = mockAdjust (mockTxOut v1) @?= mockTxOut v2

balanceTxStepTests :: [TestTree]
balanceTxStepTests =
  [ testCase "Empty OwnUtxos" $ do
      res <-
        balanceTxStep
          (mockBuildTxEnv mempty)
          Nothing
          []
          []
          mempty
          mempty
          0
          []
          []
          GYRandomImproveMultiAsset
          2_000_000

      res @?= Left GYBalancingErrorEmptyOwnUTxOs
  , testCase "No collateral needed" $ do
      Right (_, collaterals, _) <-
        balanceTxStep
          (mockBuildTxEnv [valueFromLovelace 10_000_000])
          Nothing
          []
          []
          mempty
          mempty
          0
          []
          []
          GYRandomImproveMultiAsset
          2_000_000
      collaterals @?= utxosFromList []
  , testCase "Collateral Needed" $ do
      Right (_, collaterals, _) <-
        balanceTxStep
          (mockBuildTxEnv @'PlutusV2 [valueFromLovelace 10_000_000])
          (Just (valueSingleton (GYToken (mintingPolicyId alwaysSucceeds) "A") 100, [(GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceeds, unitRedeemer)]))
          []
          []
          mempty
          mempty
          0
          []
          []
          GYRandomImproveMultiAsset
          2_000_000
      collaterals @?= utxosFromList [collateralUtxo]
  , testCase "No collateral needed to mint with a simple script" $ do
      Right (_, collaterals, _) <-
        balanceTxStep
          (mockBuildTxEnv [valueFromLovelace 10_000_000])
          (Just (valueSingleton (mockAsset "A") 100, [(GYBuildSimpleScript $ GYBuildSimpleScriptInlined $ RequireAllOf [], unitRedeemer)]))
          []
          []
          mempty
          mempty
          0
          []
          []
          GYRandomImproveMultiAsset
          2_000_000
      collaterals @?= utxosFromList []
  , testCase "No collateral needed when the amounts to mint cancel out" $ do
      Right (_, collaterals, _) <-
        balanceTxStep
          (mockBuildTxEnv @'PlutusV2 [valueFromLovelace 10_000_000])
          (Just (mempty, [(GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceeds, unitRedeemer)]))
          []
          []
          mempty
          mempty
          0
          []
          []
          GYRandomImproveMultiAsset
          2_000_000
      collaterals @?= utxosFromList []
  , testCase "Collateral needed when coin selection adds a script input" $ do
      let witness :: GYTxInWitness 'PlutusV2
          witness = GYTxInWitnessScript (GYBuildPlutusScriptInlined alwaysSucceeds) Nothing unitRedeemer
          scriptWallet = def {gytxecUtxoInputMapper = (`utxoToTxInDetailed` witness)}
      Right (_, collaterals, _) <-
        balanceTxStep
          (mockBuildTxEnv @'PlutusV2 [valueFromLovelace 10_000_000]) {gyBTxEnvExtraConfiguration = scriptWallet}
          Nothing
          []
          []
          mempty
          mempty
          0
          []
          []
          GYRandomImproveMultiAsset
          2_000_000
      collaterals @?= utxosFromList [collateralUtxo]
  , testCase "Fee covers the signature for a simple minting script" $ do
      let ownKey = fromPubKeyHash . fromJust $ addressToPubKeyHash mockChangeAddress
          otherKey = fromPubKeyHash . fromJust $ addressToPubKeyHash mockOutAddress
      ownKeyFee <- simpleMintFee ownKey
      otherKeyFee <- simpleMintFee otherKey
      -- The inputs need the signature of our own key anyway. Another key adds a signature of at least 100 bytes.
      assertBool (show (ownKeyFee, otherKeyFee)) $ otherKeyFee - ownKeyFee >= 44 * 100
  ]
 where
  simpleMintFee :: GYPaymentKeyHash -> IO Integer
  simpleMintFee key = do
    let policy = RequireSignature key
    res <-
      buildUnsignedTxBody
        (mockBuildTxEnv @'PlutusV2 [valueFromLovelace 100_000_000]) {gyBTxEnvProtocolParams = feeProtocolParams}
        GYRandomImproveMultiAsset
        []
        []
        mempty
        (Just (valueSingleton (GYToken (simpleScriptToPolicyId policy) "A") 1, [(GYBuildSimpleScript $ GYBuildSimpleScriptInlined policy, unitRedeemer)]))
        []
        []
        Nothing
        Nothing
        mempty
        Nothing
        mempty
        []
        0
    either (assertFailure . show) (pure . txBodyFee) res

{- | The Dijkstra hard fork (protocol version 12) still accepts transactions in the Conway format, and that is the
format we build: an array of four elements, body, witnesses, validity flag and auxiliary data.
-}
transactionFormatTests :: [TestTree]
transactionFormatTests =
  [ testCase "Protocol version 11 parameters" $ buildsConwayTx (natVersion @11)
  , testCase "Protocol version 12 parameters" $ buildsConwayTx (natVersion @12)
  ]
 where
  buildsConwayTx :: Version -> Assertion
  buildsConwayTx version = do
    let env = mockBuildTxEnv @'PlutusV2 [valueFromLovelace 100_000_000]
        params =
          feeProtocolParams
            & Ledger.ppProtocolVersionL .~ Ledger.ProtVer version 0
    res <-
      buildUnsignedTxBody
        env {gyBTxEnvProtocolParams = params}
        GYRandomImproveMultiAsset
        []
        [mockTxOutFromLovelace 5_000_000]
        mempty
        Nothing
        []
        []
        Nothing
        Nothing
        mempty
        Nothing
        mempty
        []
        0
    tx <- either (assertFailure . show) (pure . unsignedTx) res
    let cbor = txToCBOR tx
    BS.head cbor @?= 0x84
    either (assertFailure . show) (@?= getTxBody tx) $ getTxBody <$> txFromCBOR cbor

plutusV4Tests :: [TestTree]
plutusV4Tests =
  [ testCase "Hash and size" $ do
      let bytes = SBS.toShort $ BS.pack [0x46, 0x01, 0x01, 0x00, 0x22, 0x00, 0x11]
          v4 = scriptFromSerialisedScript @'PlutusV4 bytes
          v3 = scriptFromSerialisedScript @'PlutusV3 bytes
      -- Blake2b-224 of the language tag 4 and the bytes.
      scriptHash v4 @?= "ad0a6b486c3b83b4ab845ff24b272b4fe8eb5df66b2a334d1a9dc816"
      scriptSize (GYPlutusScript v4) @?= scriptSize (GYPlutusScript v3)
  , testCase "Refused as minting policy" $
      build [] (Just (valueSingleton (GYToken (mintingPolicyId alwaysSucceedsV4) "A") 1, [(GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV4, unitRedeemer)])) mempty
  , testCase "Refused in an output" $
      build [(mockTxOutFromLovelace 5_000_000) {gyTxOutRefS = Just $ GYPlutusScript alwaysSucceedsV4}] Nothing mempty
  , testCase "Refused in a reference input" $
      build [] Nothing $
        utxosFromList [collateralUtxo {utxoRefScript = Just $ GYPlutusScript alwaysSucceedsV4}]
  ]
 where
  alwaysSucceedsV4 :: GYScript 'PlutusV4
  alwaysSucceedsV4 = fromJust $ scriptFromCBOR "4e4d01000033222220051200120011"

  build outs mint refIns = do
    res <-
      buildUnsignedTxBody
        (mockBuildTxEnv @'PlutusV2 [valueFromLovelace 100_000_000]) {gyBTxEnvProtocolParams = feeProtocolParams}
        GYRandomImproveMultiAsset
        []
        outs
        refIns
        mint
        []
        []
        Nothing
        Nothing
        mempty
        Nothing
        mempty
        []
        0
    case res of
      Left GYBuildTxPlutusV4NotSupported -> pure ()
      other -> assertFailure $ "Expected GYBuildTxPlutusV4NotSupported, but got " <> show other

-------------------------------------------------------------------------------
-- Mock Values
-------------------------------------------------------------------------------

mockOutAddress :: GYAddress
mockOutAddress = unsafeAddressFromText "addr_test1qr30nkfx28r452r3006kytnpvn39zv7c2m5uqt4zrg35mly35pesdyk43wnxk3edkkw74ak56n4zh67reqjhcfp3mm7qtyekt4"

mockChangeAddress :: GYAddress
mockChangeAddress = unsafeAddressFromText "addr_test1qrsuhwqdhz0zjgnf46unas27h93amfghddnff8lpc2n28rgmjv8f77ka0zshfgssqr5cnl64zdnde5f8q2xt923e7ctqu49mg5"

mockTxOutFromLovelace :: Integer -> GYTxOut v
mockTxOutFromLovelace = mockTxOut . valueFromLovelace

mockTxOut :: GYValue -> GYTxOut v
mockTxOut = mkGYTxOutNoDatum mockOutAddress

mockTxId :: GYTxId
mockTxId = "4293386fef391299c9886dc0ef3e8676cbdbc2c9f2773507f1f838e00043a189"

mockTxOutRef :: GYTxOutRef
mockTxOutRef = "4293386fef391299c9886dc0ef3e8676cbdbc2c9f2773507f1f838e00043a189#1"

mockAsset :: GYTokenName -> GYAssetClass
mockAsset = GYToken "005eaf690cba88f441494e42f5edce9bd7f595c56f99687e2fa0aad4"

-- | A Plutus V2 script that always succeeds.
alwaysSucceeds :: GYScript 'PlutusV2
alwaysSucceeds = fromJust $ scriptFromCBOR "4e4d01000033222220051200120011"

mockProtocolParams :: ApiProtocolParameters
mockProtocolParams =
  Ledger.emptyPParams
    & Ledger.ppCoinsPerUTxOByteL .~ Ledger.CoinPerByte (compactCoinOrError (Ledger.Coin 4_310))
    & Ledger.ppMaxValSizeL .~ 5_000

-- | 'mockProtocolParams' with fees and limits like those of mainnet.
feeProtocolParams :: ApiProtocolParameters
feeProtocolParams =
  mockProtocolParams
    & Ledger.ppMaxTxSizeL .~ 16_384
    & Ledger.ppTxFeePerByteL .~ Ledger.CoinPerByte (compactCoinOrError (Ledger.Coin 44))
    & Ledger.ppTxFeeFixedL .~ Ledger.Coin 155_381
    & Ledger.ppPricesL .~ Ledger.Prices {prMem = fromJust $ boundRational 0.0577, prSteps = fromJust $ boundRational 0.0000721}
    & Ledger.ppMaxTxExUnitsL .~ Ledger.ExUnits {exUnitsMem = 14_000_000, exUnitsSteps = 10_000_000_000}
    & Ledger.ppCollateralPercentageL .~ 150

collateralUtxo :: GYUTxO
collateralUtxo =
  GYUTxO
    { utxoRef = mockTxOutRef
    , utxoAddress = mockChangeAddress
    , utxoValue = valueFromLovelace 1_234_567
    , utxoOutDatum = GYOutDatumNone
    , utxoRefScript = Nothing
    }

mockBuildTxEnv :: forall v. [GYValue] -> GYBuildTxEnv v
mockBuildTxEnv wallet =
  GYBuildTxEnv
    { gyBTxEnvSystemStart = mockSystemStart
    , gyBTxEnvEraHistory = Api.EraHistory mainnetEraHist
    , gyBTxEnvProtocolParams = mockProtocolParams
    , gyBTxEnvPools = Set.empty
    , gyBTxEnvOwnUtxos = buildOwnUtxos wallet
    , gyBTxEnvChangeAddr = mockChangeAddress
    , gyBTxEnvCollateral = collateralUtxo
    , gyBTxEnvExtraConfiguration = def
    }
 where
  mockSystemStart = gyscSystemStart $ simpleSlotConfig (posixSecondsToUTCTime 0) 1

buildOwnUtxos :: [GYValue] -> GYUTxOs
buildOwnUtxos =
  utxosFromList
    . zipWith
      ( \i v ->
          GYUTxO
            (txOutRefFromTuple (mockTxId, i))
            mockChangeAddress
            v
            GYOutDatumNone
            Nothing
      )
      [0 ..]
