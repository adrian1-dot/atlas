module GeniusYield.Test.GYTxBody (
  alwaysSucceeds,
  buildOwnUtxos,
  alwaysSucceedsV3,
  alwaysSucceedsV4,
  feeConwayParams,
  feeDijkstraParams,
  feeProtocolParams,
  gyTxBodyTests,
  mockChangeAddress,
  mockOutAddress,
  mockTxId,
  mockTxOutFromLovelace,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger (knownNonZeroBounded)
import Cardano.Ledger.Coin (compactCoinOrError)
import Cardano.Ledger.Core qualified as Ledger (translateEra')
import Cardano.Ledger.Plutus qualified as Ledger (mkCostModel, mkCostModels)
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm, encodeTerm)
import Codec.CBOR.Write (toStrictByteString)
import Control.Lens ((&), (.~), (^.))
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (
  Assertion,
  assertBool,
  assertFailure,
  testCase,
  (@?=),
 )

import GeniusYield.TxBuilder.Common (maximumRequiredCollateralLovelace)
import GeniusYield.Types

import Data.Default (Default (..))
import GeniusYield.Providers.Common (mainnetEraHist, mainnetPlutusV3CostModel)
import GeniusYield.Transaction (
  GYBuildTxEnv (..),
  GYCoinSelectionStrategy (..),
  balanceTxStep,
  buildUnsignedTxBody,
 )
import GeniusYield.Transaction.CBOR (simplifyTxCbor)
import GeniusYield.Transaction.Common (
  GYBalancingError (..),
  GYBuildTxError (..),
  GYTxDijkstraFeatures (..),
  GYTxExtraConfiguration (..),
  GYTxInDetailed,
  adjustTxOut,
  minimumUTxO,
  refScriptFee,
  utxoToTxInDetailed,
 )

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
    , testGroup "Transactions in the Dijkstra format" dijkstraFormatTests
    , testGroup "Guards, direct deposits and account balances" dijkstraFeatureTests
    , testGroup "Signature fees" signatureFeeTests
    , goldenVsString "Conway transactions" ("fixtures" </> "conway-transactions.txt") $ recordTransactions buildParts transactionExamples
    , goldenVsString "Dijkstra transactions" ("fixtures" </> "dijkstra-transactions.txt") $
        recordTransactions (fmap Right . buildDijkstra) $
          transactionExamples <> [("Plutus V4 " <> name, parts) | (name, parts) <- plutusV4Examples] <> dijkstraFeatureExamples
    , testGroup "Dijkstra ledger" dijkstraLedgerTests
    , testCase "A transaction that is too big says so, although its fee needs too much collateral" $ do
        let metadata = metadataMsg $ fromString $ replicate 80_000 'x'
            mint = Just (valueSingleton (GYToken (mintingPolicyId alwaysSucceedsV3) "A") 1, [(GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV3, unitRedeemer)])
        buildParts emptyParts {partsMetadata = metadata, partsMint = mint} >>= \case
          Left (GYBuildTxSizeTooBig _ _) -> pure ()
          other -> assertFailure $ "Expected GYBuildTxSizeTooBig, but got " <> show other
    , testCase "Maximum required collateral" $
        -- 150% of the highest fee: 44 * 16384 + 155381 for the size, 807800 for the memory and 721000 for the steps.
        maximumRequiredCollateralLovelace feeProtocolParams 0 @?= 3_607_616
    , testCase "Maximum required collateral follows the price steps for reference scripts" $ do
        let size = 60_000
            perByte = fromJust $ Ledger.boundRational 15
            conway = ConwayProtocolParameters $ feeConwayParams & Ledger.ppMinFeeRefScriptCostPerByteL .~ perByte
            dijkstra multiplier =
              DijkstraProtocolParameters $
                feeDijkstraParams
                  & Ledger.ppMinFeeRefScriptCostPerByteL .~ perByte
                  & Ledger.ppRefScriptCostMultiplierL .~ fromJust (Ledger.boundRational multiplier)
                  & Ledger.ppRefScriptCostStrideL .~ Ledger.knownNonZeroBounded @25_600
            -- 150% of the price: two full steps at 15 and 18 per byte, and the remaining 8800 bytes at 21.6.
            conwayExpected = 3_607_616 + 1_552_320
        maximumRequiredCollateralLovelace conway size @?= conwayExpected
        maximumRequiredCollateralLovelace (dijkstra 1.2) size @?= conwayExpected
        assertBool "A higher multiplier costs more" $ maximumRequiredCollateralLovelace (dijkstra 2) size > conwayExpected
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
          mempty
          mempty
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
          mempty
          mempty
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
          mempty
          mempty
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
          mempty
          mempty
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
          mempty
          mempty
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
          mempty
          mempty
          []
          []
          GYRandomImproveMultiAsset
          2_000_000
      collaterals @?= utxosFromList [collateralUtxo]
  ]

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
          ConwayProtocolParameters $
            feeConwayParams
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
        mempty
        []
        mempty
    tx <- either (assertFailure . show) (pure . unsignedTx) res
    let cbor = txToCBOR tx
    BS.head cbor @?= 0x84
    either (assertFailure . show) (@?= getTxBody tx) $ getTxBody <$> txFromCBOR cbor

plutusV4Tests :: [TestTree]
plutusV4Tests =
  testCase
    "Hash and size"
    ( do
        let bytes = SBS.toShort $ BS.pack [0x46, 0x01, 0x01, 0x00, 0x22, 0x00, 0x11]
            v4 = scriptFromSerialisedScript @'PlutusV4 bytes
            v3 = scriptFromSerialisedScript @'PlutusV3 bytes
        -- Blake2b-224 of the language tag 4 and the bytes.
        scriptHash v4 @?= "ad0a6b486c3b83b4ab845ff24b272b4fe8eb5df66b2a334d1a9dc816"
        scriptSize (GYPlutusScript v4) @?= scriptSize (GYPlutusScript v3)
    )
    -- The ledger runs no script for this kind of proposal, so there is no transaction to accept.
    : refused "to propose" emptyParts {partsProposals = [(GYProposalProcedurePB v4StakeAddress InfoAction mockAnchor, v4Witness)]}
    : concat [[refused name parts, accepted name parts] | (name, parts) <- plutusV4Examples]
 where
  refused name parts =
    testCase ("Refused in the Conway format " <> name) $
      buildParts parts >>= \case
        Left GYBuildTxPlutusV4NotSupported -> pure ()
        other -> assertFailure $ "Expected GYBuildTxPlutusV4NotSupported, but got " <> show other

  accepted name parts = testCase ("Accepted in the Dijkstra format " <> name) $ buildsDijkstraTx parts

dijkstraFormatTests :: [TestTree]
dijkstraFormatTests =
  testCase
    "Refused without the parameters of the Dijkstra era"
    ( buildParts emptyParts {partsConfig = def {gytxecEra = GYDijkstra}} >>= \case
        Left GYBuildTxDijkstraParametersMissing -> pure ()
        other -> assertFailure $ "Expected GYBuildTxDijkstraParametersMissing, but got " <> show other
    )
    : testCase
      "Read from an array of indefinite length"
      ( do
          tx <- unsignedTx <$> buildDijkstra emptyParts
          let cbor = txToCBOR tx
          (txToHex <$> txFromCBOR (BS.cons 0x9f (BS.tail cbor) <> BS.singleton 0xff)) @?= Right (txToHex tx)
      )
    : testCase
      "Required signers"
      ( do
          body <- buildDijkstra emptyParts {partsSigners = Set.singleton signer}
          txBodyReqSignatories body @?= Set.singleton signer
      )
    : [testCase name $ buildsDijkstraTx parts | (name, parts) <- transactionExamples]
 where
  signer = fromJust $ addressToPubKeyHash mockOutAddress

-- | The transaction is in the Dijkstra format: an array of three elements, because the validity flag is gone.
buildsDijkstraTx :: TxParts -> Assertion
buildsDijkstraTx parts = do
  body <- buildDijkstra parts
  let tx = unsignedTx body
      cbor = txToCBOR tx
  BS.head cbor @?= 0x83
  txEra tx @?= GYDijkstra
  (txToHex <$> txFromCBOR cbor) @?= Right (txToHex tx)

buildDijkstra :: TxParts -> IO GYTxBody
buildDijkstra parts =
  either (assertFailure . show) pure
    =<< buildPartsWith (DijkstraProtocolParameters feeDijkstraParams) parts {partsConfig = (partsConfig parts) {gytxecEra = GYDijkstra}}

-- | What changes for both formats when the ledger is in the Dijkstra era.
dijkstraLedgerTests :: [TestTree]
dijkstraLedgerTests =
  [ testCase ("The price steps for reference scripts are those of the ledger: " <> show era <> ", " <> name) $ do
      let params =
            feeDijkstraParams
              & Ledger.ppMinFeeRefScriptCostPerByteL .~ fromJust (Ledger.boundRational 15)
              & Ledger.ppRefScriptCostMultiplierL .~ fromJust (Ledger.boundRational 2)
              & Ledger.ppRefScriptCostStrideL .~ Ledger.knownNonZeroBounded @10
          feeWith refScript = txBodyFee <$> buildOn params era emptyParts {partsRefIns = utxosFromList [collateralUtxo {utxoRefScript = refScript}]}
      without <- feeWith Nothing
      with <- feeWith $ Just script
      with - without @?= Ledger.unCoin (refScriptFee params $ scriptSize script)
  | era <- [GYConway, GYDijkstra]
  , (name, script) <-
      [("Plutus script", GYPlutusScript alwaysSucceedsV3), ("simple script", GYSimpleScript plain)]
        <> [("simple script with a guard", GYSimpleScript $ RequireAllOf [RequireGuard $ GYPaymentCredentialByScript mockScriptHash]) | era == GYDijkstra]
  ]
    <> [ testCase ("A script that an output carries is not in the witnesses: " <> show era) $ do
           body <- buildOn feeDijkstraParams era mintAndCreate
           witnessScripts body @?= 0
       | era <- [GYConway, GYDijkstra]
       ]
    <> [ testCase ("A script that " <> place <> " carries: " <> name) $ do
           body <- build params era parts
           witnessScripts body @?= expected
       | (name, params, era) <-
           [ ("Conway ledger", feeProtocolParams, GYConway)
           , ("Dijkstra ledger, Conway format", DijkstraProtocolParameters feeDijkstraParams, GYConway)
           , ("Dijkstra ledger, Dijkstra format", DijkstraProtocolParameters feeDijkstraParams, GYDijkstra)
           ]
       , (place, parts, expected) <-
           [ ("a reference input", mintOnly {partsRefIns = utxosFromList [scriptUtxo]}, 0)
           , ("a spent input", mintOnly {partsIns = [utxoToTxInDetailed scriptUtxo GYTxInWitnessKey]}, 0)
           , ("the fee UTxO", mintOnly {partsConfig = def {gytxecFeeUtxo = Just scriptUtxo}}, 0)
           , ("no input", mintOnly, 1)
           , ("a reference input that a mapper removes", mintOnly {partsRefIns = utxosFromList [scriptUtxo], partsConfig = def {gytxecPreBodyContentMapper = const $ Exp.setTxInsReference $ Exp.TxInsReference [] Set.empty}}, 1)
           ]
       ]
    <> [ testCase "A script that an output carries is not in the witnesses: provider without Dijkstra parameters" $ do
           let params = ConwayProtocolParameters $ feeConwayParams & Ledger.ppProtocolVersionL .~ Ledger.ProtVer (natVersion @12) 0
           body <- either (assertFailure . show) pure =<< buildPartsWith params mintAndCreate
           witnessScripts body @?= 0
       , testCase "A Conway ledger needs that script in the witnesses" $ do
           body <- either (assertFailure . show) pure =<< buildParts mintAndCreate
           witnessScripts body @?= 1
       , testCase "The bytes of a sub-transaction stay the same" $ do
           (tx, subTx) <- withSubTransaction . unsignedTx <$> buildDijkstra emptyParts
           simplified <- either (assertFailure . show) pure $ simplifyTxCbor tx
           assertBool (txToHex simplified) $ subTx `BS.isInfixOf` txToCBOR simplified
       , testCase "The signatures of a witness set with a Plutus V4 script are read" $ do
           let signature = "8258206400a17ee58ce12a54c6edb7b964f0eb217e00dac75f2a47eccb6eedd02809a4584048bfa2dbf21514cafd1425b0072c67dd09cce82f5688169cff4761ca47e6557371ecc1ccbadde231dee179cf17d9dac29a61ac64ff9ef2dbd94968ec26301801"
           expected <- either assertFailure pure $ txWitFromHexBS $ "a100d9010281" <> signature
           txWitFromHexBS ("a200d9010281" <> signature <> "08d901028146450101002499") @?= Right expected
       , testCase "The size of a simple script is that of its Conway encoding" $
           scriptSize (GYSimpleScript plain) @?= BS.length (Api.serialiseToCBOR $ Api.SimpleScript $ simpleScriptToApi plain)
       , testCase "Something that is no transaction in either format" $
           case txFromCBOR "\x80" of
             Left _ -> pure ()
             Right tx -> assertFailure $ txToHex tx
       ]
 where
  plain = RequireAllOf [RequireTimeAfter $ slotFromWord64 1_000, RequireMOf 1 [RequireSignature $ fromPubKeyHash $ fromJust $ addressToPubKeyHash mockOutAddress, RequireAnyOf []]]

  mintAndCreate =
    emptyParts
      { partsMint = Just (valueSingleton (GYToken (mintingPolicyId alwaysSucceedsV3) "A") 1, [(GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV3, unitRedeemer)])
      , partsOuts = [(mockTxOutFromLovelace 5_000_000) {gyTxOutRefS = Just $ GYPlutusScript alwaysSucceedsV3}]
      }

  mintOnly = mintAndCreate {partsOuts = []}
  scriptUtxo = collateralUtxo {utxoRef = txOutRefFromTuple (mockTxId, 8), utxoValue = valueFromLovelace 10_000_000, utxoRefScript = Just $ GYPlutusScript alwaysSucceedsV3}

  buildOn = build . DijkstraProtocolParameters

  build params era parts =
    either (assertFailure . show) pure
      =<< buildPartsWith params parts {partsConfig = (partsConfig parts) {gytxecEra = era}}

  witnessScripts :: GYTxBody -> Int
  witnessScripts body = case unsignedTx body of
    GYTx era (Api.ShelleyTx _ tx) -> Exp.obtainCommonConstraints era $ Map.size $ tx ^. Ledger.witsTxL . Ledger.scriptTxWitsL

{- | Adds a sub-transaction to a Dijkstra transaction, and also returns the bytes of its body. The keys of its body are
not sorted.
-}
withSubTransaction :: GYTx -> (GYTx, BS.ByteString)
withSubTransaction tx = (either error id $ txFromCBOR $ encode $ add $ either (error . show) snd $ deserialiseFromBytes decodeTerm $ LBS8.fromStrict $ txToCBOR tx, encode subBody)
 where
  encode = toStrictByteString . encodeTerm
  add (TList (TMap body : rest)) = TList $ TMap (body <> [(TInt 23, TTagged 258 $ TList [TList [subBody, TMap [], TNull]])]) : rest
  add _ = error "not a transaction"
  subBody = TMap [(TInt 1, TList []), (TInt 0, TTagged 258 $ TList [TList [TBytes $ BS.replicate 32 7, TInt 0]])]

-- | What only the Dijkstra format has.
dijkstraFeatureTests :: [TestTree]
dijkstraFeatureTests =
  concat [[refused name parts, testCase ("Accepted in the Dijkstra format: " <> name) $ buildsDijkstraTx parts] | (name, parts) <- dijkstraFeatureExamples]
    <> [ testCase "A direct deposit is paid by the wallet" $ do
           without <- buildDijkstra emptyParts
           with <- buildDijkstra emptyParts {partsFeatures = mempty {gytxdfDirectDeposits = Map.singleton v4StakeAddress 3_000_000}}
           spent with - spent without @?= 3_000_000
       , testCase "A Plutus guard needs collateral" $ do
           body <- buildDijkstra emptyParts {partsFeatures = guardedBy $ GYBuildPlutusScript v4Script}
           txBodyCollateral body @?= Set.singleton (utxoRef collateralUtxo)
       , testCase "A simple guard needs no collateral" $ do
           body <- buildDijkstra emptyParts {partsFeatures = guardedBy $ GYBuildSimpleScript $ GYBuildSimpleScriptInlined $ RequireAllOf []}
           txBodyCollateral body @?= mempty
       , testCase "Combined features" $ do
           let feature amount redeemer range =
                 mempty
                   { gytxdfGuards = [(GYBuildPlutusScript v4Script, redeemerFromPlutusData (redeemer :: Integer))]
                   , gytxdfDirectDeposits = Map.singleton v4StakeAddress amount
                   , gytxdfAccountBalances = Map.singleton v4StakeAddress range
                   }
           -- The first redeemer counts, deposits add up, and a balance must be in both ranges.
           feature 1 1 (accountBalanceAtLeast 5 <> accountBalanceBelow 20)
             <> feature 2 2 (accountBalanceAtLeast 10)
             @?= feature 3 1 (GYAccountBalanceRange (Just 10) (Just 20))
       , testCase "Account balances and those of the ledger" $
           forM_ [accountBalanceAtLeast 5, accountBalanceBelow 5, accountBalanceExactly 5, accountBalanceExactly 0, accountBalanceAtLeast 5 <> accountBalanceBelow 9] $ \range ->
             accountBalanceRangeFromLedger (accountBalanceRangeToLedger range) @?= range
       , testCase "An account balance without bounds still asks for a registered account" $
           accountBalanceRangeFromLedger (accountBalanceRangeToLedger $ GYAccountBalanceRange Nothing Nothing) @?= accountBalanceAtLeast 0
       , testCase "Coin selection covers a direct deposit" $ do
           Right (ins, _, _) <-
             balanceTxStep
               (mockBuildTxEnv @'PlutusV2 [valueFromLovelace 4_000_000, valueFromLovelace 4_000_000])
               Nothing
               []
               []
               mempty
               mempty
               0
               mempty {gytxdfDirectDeposits = Map.singleton v4StakeAddress 5_000_000}
               mempty
               []
               []
               GYLargestFirstMultiAsset
               1_000_000
           length ins @?= 2
       , testCase "The wallet pays a direct deposit, not the fee UTxO" $ do
           let feeUtxo = collateralUtxo {utxoRef = txOutRefFromTuple (mockTxId, 7), utxoAddress = mockOutAddress, utxoValue = valueFromLovelace 10_000_000}
           body <- buildDijkstra emptyParts {partsConfig = def {gytxecFeeUtxo = Just feeUtxo}, partsFeatures = mempty {gytxdfDirectDeposits = Map.singleton v4StakeAddress 3_000_000}}
           sum [valueAda $ utxoValue utxo | utxo <- utxosToList $ txBodyUTxOs body, utxoAddress utxo == mockOutAddress] @?= 10_000_000 - txBodyFee body
       , testCase "A guard that is given twice runs once, with the first redeemer" $ do
           let guard redeemer = (GYBuildPlutusScript v4Script, redeemerFromPlutusData (redeemer :: Integer))
               guarded guards = txToHex . unsignedTx <$> buildDijkstra emptyParts {partsFeatures = mempty {gytxdfGuards = guards}}
           twice <- guarded [guard 1, guard 2]
           once <- guarded [guard 1]
           twice @?= once
       ]
 where
  refused name parts =
    testCase ("Refused in the Conway format: " <> name) $
      buildParts parts >>= \case
        Left GYBuildTxDijkstraFormatNeeded -> pure ()
        other -> assertFailure $ "Expected GYBuildTxDijkstraFormatNeeded, but got " <> show other

  -- What leaves the wallet, without the fee. It pays from a single UTxO.
  spent body = 100_000_000 - txBodyFee body - sum [valueAda $ utxoValue utxo | utxo <- utxosToList $ txBodyUTxOs body]

dijkstraFeatureExamples :: [(String, TxParts)]
dijkstraFeatureExamples =
  [ ("Plutus guard", emptyParts {partsFeatures = guardedBy $ GYBuildPlutusScript v4Script})
  , ("Plutus guard by reference", emptyParts {partsRefIns = utxosFromList [referenceUtxo $ GYPlutusScript alwaysSucceedsV4], partsFeatures = guardedBy $ GYBuildPlutusScript $ GYBuildPlutusScriptReference (utxoRef $ referenceUtxo $ GYPlutusScript alwaysSucceedsV4) alwaysSucceedsV4})
  , ("simple guard", emptyParts {partsFeatures = guardedBy $ simple $ RequireSignature key})
  , ("guards of every kind", emptyParts {partsSigners = Set.singleton $ toPubKeyHash key, partsFeatures = guardedBy (GYBuildPlutusScript v4Script) <> guardedBy (simple $ RequireSignature key)})
  , ("simple script that asks for a guard", emptyParts {partsMint = Just (valueSingleton (GYToken (simpleScriptToPolicyId asksForGuard) "A") 1, [(simple asksForGuard, unitRedeemer)]), partsFeatures = guardedBy $ GYBuildPlutusScript v4Script})
  , ("reference script that asks for a guard", emptyParts {partsRefIns = utxosFromList [referenceUtxo $ GYSimpleScript asksForGuard]})
  , ("output script that asks for a guard", emptyParts {partsOuts = [(mockTxOutFromLovelace 5_000_000) {gyTxOutRefS = Just $ GYSimpleScript asksForGuard}]})
  , ("direct deposit", emptyParts {partsFeatures = mempty {gytxdfDirectDeposits = Map.singleton v4StakeAddress 3_000_000}})
  , ("account balance", emptyParts {partsFeatures = mempty {gytxdfAccountBalances = Map.singleton v4StakeAddress $ accountBalanceAtLeast 5 <> accountBalanceBelow 9}})
  ]
 where
  key = fromPubKeyHash $ fromJust $ addressToPubKeyHash mockOutAddress
  simple = GYBuildSimpleScript . GYBuildSimpleScriptInlined
  asksForGuard = RequireGuard $ GYPaymentCredentialByScript $ scriptHash alwaysSucceedsV4
  referenceUtxo script = collateralUtxo {utxoRef = txOutRefFromTuple (mockTxId, 8), utxoRefScript = Just script}

guardedBy :: GYBuildScript 'PlutusV2 -> GYTxDijkstraFeatures 'PlutusV2
guardedBy script = mempty {gytxdfGuards = [(script, unitRedeemer)]}

plutusV4Examples :: [(String, TxParts)]
plutusV4Examples =
  [ ("to mint", emptyParts {partsMint = Just (valueSingleton (GYToken (mintingPolicyId alwaysSucceedsV4) "A") 1, [(GYBuildPlutusScript v4Script, unitRedeemer)])})
  , ("to spend an input", emptyParts {partsIns = [utxoToTxInDetailed v4ScriptUtxo $ GYTxInWitnessScript v4Script Nothing unitRedeemer]})
  , ("to withdraw", emptyParts {partsWdrls = [GYTxWdrl v4StakeAddress 0 v4Witness]})
  , ("in a certificate", emptyParts {partsCerts = [mkStakeAddressDeregistrationCertificate v4StakeCredential v4Witness]})
  , ("to vote", emptyParts {partsVotes = Map.singleton (DRepVoter $ GYCredentialByScript $ scriptHash alwaysSucceedsV4) (v4Witness, Map.singleton (GYGovActionId mockTxId 0) $ GYVotingProcedure Yes Nothing)})
  , ("as the reference script of an input", emptyParts {partsIns = [utxoToTxInDetailed v4Utxo GYTxInWitnessKey]})
  , ("as the reference script of a reference input", emptyParts {partsRefIns = utxosFromList [v4Utxo]})
  , ("as the reference script of the fee UTxO", emptyParts {partsConfig = def {gytxecFeeUtxo = Just v4Utxo}})
  , ("as the reference script of an output", emptyParts {partsOuts = [(mockTxOutFromLovelace 5_000_000) {gyTxOutRefS = Just $ GYPlutusScript alwaysSucceedsV4}]})
  ]
 where
  v4Utxo = collateralUtxo {utxoRef = txOutRefFromTuple (mockTxId, 7), utxoValue = valueFromLovelace 10_000_000, utxoRefScript = Just $ GYPlutusScript alwaysSucceedsV4}
  v4ScriptUtxo = v4Utxo {utxoAddress = addressFromValidatorHash GYTestnetPreprod $ scriptHash alwaysSucceedsV4, utxoRefScript = Nothing}

alwaysSucceedsV4 :: GYScript 'PlutusV4
alwaysSucceedsV4 = fromJust $ scriptFromCBOR "46450101002499"

v4Script :: GYBuildPlutusScript 'PlutusV2
v4Script = GYBuildPlutusScriptInlined alwaysSucceedsV4

v4Witness :: GYTxBuildWitness 'PlutusV2
v4Witness = GYTxBuildWitnessPlutusScript v4Script unitRedeemer

v4StakeCredential :: GYStakeCredential
v4StakeCredential = GYStakeCredentialByScript $ scriptHash alwaysSucceedsV4

v4StakeAddress :: GYStakeAddress
v4StakeAddress = stakeAddressFromCredential GYTestnetPreprod v4StakeCredential

-- | The keys of simple scripts, which the ledger's own fee calculation does not count.
signatureFeeTests :: [TestTree]
signatureFeeTests =
  [ paysForSignature "a simple minting script" $ \key ->
      let policy = RequireSignature key
       in emptyParts {partsMint = Just (valueSingleton (GYToken (simpleScriptToPolicyId policy) "A") 1, [(GYBuildSimpleScript $ GYBuildSimpleScriptInlined policy, unitRedeemer)])}
  , paysForSignature "a simple script that withdraws" $ \key ->
      emptyParts {partsWdrls = [GYTxWdrl (stakeAddressFromCredential GYTestnetPreprod $ GYStakeCredentialByScript mockScriptHash) 0 $ simpleWitness key]}
  , paysForSignature "a simple script in a certificate" $ \key ->
      emptyParts {partsCerts = [mkStakeAddressDeregistrationCertificate (GYStakeCredentialByScript mockScriptHash) $ simpleWitness key]}
  ]
 where
  paysForSignature name parts = testCase ("Fee covers the signature for " <> name) $ do
    let feeFor key = either (assertFailure . show) (pure . txBodyFee) =<< buildParts (parts key)
        paymentKey = fromPubKeyHash . fromJust . addressToPubKeyHash
    ownKeyFee <- feeFor $ paymentKey mockChangeAddress
    otherKeyFee <- feeFor $ paymentKey mockOutAddress
    -- The inputs need the signature of our own key anyway. Another key adds a signature of at least 100 bytes.
    assertBool (show (ownKeyFee, otherKeyFee)) $ otherKeyFee - ownKeyFee >= 44 * 100

  simpleWitness = GYTxBuildWitnessSimpleScript . GYBuildSimpleScriptInlined . RequireSignature

{- | The bytes of transactions that use each part of the builder.

They show when a change to the builder or an upgrade of @cardano-api@ changes the transactions or their fees.
-}
recordTransactions :: (TxParts -> IO (Either GYBuildTxError GYTxBody)) -> [(String, TxParts)] -> IO LBS8.ByteString
recordTransactions builder = fmap LBS8.unlines . traverse build
 where
  build (name, parts) = do
    body <- either (assertFailure . ((name <> ": ") <>) . show) pure =<< builder parts
    pure $ LBS8.pack $ name <> " " <> show (txBodyFee body) <> " " <> txToHex (unsignedTx body)

transactionExamples :: [(String, TxParts)]
transactionExamples =
  [ ("payment", emptyParts {partsOuts = [mockTxOutFromLovelace 5_000_000]})
  , ("inline-datum", emptyParts {partsOuts = [(mockTxOutFromLovelace 5_000_000) {gyTxOutDatum = Just (datumFromPlutusData (42 :: Integer), GYTxOutUseInlineDatum)}]})
  , ("datum-in-witnesses", emptyParts {partsOuts = [(mockTxOutFromLovelace 5_000_000) {gyTxOutDatum = Just (datumFromPlutusData (42 :: Integer), GYTxOutDontUseInlineDatum)}]})
  , ("reference-script-output", emptyParts {partsOuts = [(mockTxOutFromLovelace 5_000_000) {gyTxOutRefS = Just $ GYPlutusScript alwaysSucceeds}]})
  , ("reference-input", emptyParts {partsRefIns = utxosFromList [collateralUtxo {utxoRefScript = Just $ GYPlutusScript alwaysSucceeds}]})
  , ("simple-mint", emptyParts {partsMint = Just (valueSingleton (GYToken (simpleScriptToPolicyId simpleScript) "A") 1, [(GYBuildSimpleScript $ GYBuildSimpleScriptInlined simpleScript, unitRedeemer)])})
  , ("plutus-mint", emptyParts {partsMint = Just (valueSingleton (GYToken (mintingPolicyId alwaysSucceedsV3) "A") 1, [(GYBuildPlutusScript v3Script, unitRedeemer)])})
  , ("plutus-spend", emptyParts {partsIns = [utxoToTxInDetailed scriptUtxo $ GYTxInWitnessScript v3Script Nothing unitRedeemer]})
  , ("plutus-withdraw", emptyParts {partsWdrls = [GYTxWdrl v3StakeAddress 1_000_000 v3Witness]})
  , ("certificates", emptyParts {partsCerts = [mkStakeAddressRegistrationCertificate v3StakeCredential v3Witness, mkStakeAddressDeregistrationCertificate v3StakeCredential v3Witness]})
  , ("vote", emptyParts {partsVotes = Map.singleton (DRepVoter $ GYCredentialByScript $ scriptHash alwaysSucceedsV3) (v3Witness, Map.singleton (GYGovActionId mockTxId 0) $ GYVotingProcedure Yes $ Just mockAnchor)})
  , ("proposal", emptyParts {partsProposals = [(GYProposalProcedurePB v3StakeAddress InfoAction mockAnchor, GYTxBuildWitnessKey)]})
  , ("fee-utxo", emptyParts {partsConfig = def {gytxecFeeUtxo = Just collateralUtxo {utxoValue = valueFromLovelace 10_000_000}}, partsOuts = [mockTxOutFromLovelace 5_000_000]})
  , ("metadata", emptyParts {partsMetadata = metadataMsg "A message"})
  , ("validity-range", emptyParts {partsValidity = (Just $ slotFromWord64 10, Just $ slotFromWord64 1_000)})
  , ("required-signer", emptyParts {partsSigners = Set.singleton $ fromJust $ addressToPubKeyHash mockOutAddress})
  , ("donation", emptyParts {partsDonation = 2_000_000})
  , ("mint-by-reference", emptyParts {partsRefIns = utxosFromList [referenceUtxo], partsMint = Just (valueSingleton (GYToken (mintingPolicyId alwaysSucceedsV3) "A") 1, [(GYBuildPlutusScript $ GYBuildPlutusScriptReference (utxoRef referenceUtxo) alwaysSucceedsV3, unitRedeemer)])})
  , ("spend-with-datum-hash", emptyParts {partsIns = [utxoToTxInDetailed scriptUtxo {utxoOutDatum = GYOutDatumHash $ hashDatum datum} $ GYTxInWitnessScript v3Script (Just datum) unitRedeemer]})
  ]
 where
  datum = datumFromPlutusData (42 :: Integer)
  referenceUtxo = collateralUtxo {utxoRef = txOutRefFromTuple (mockTxId, 8), utxoRefScript = Just $ GYPlutusScript alwaysSucceedsV3}
  simpleScript = RequireSignature $ fromPubKeyHash $ fromJust $ addressToPubKeyHash mockOutAddress
  v3Script = GYBuildPlutusScriptInlined alwaysSucceedsV3
  v3Witness = GYTxBuildWitnessPlutusScript v3Script unitRedeemer
  v3StakeCredential = GYStakeCredentialByScript $ scriptHash alwaysSucceedsV3
  v3StakeAddress = stakeAddressFromCredential GYTestnetPreprod v3StakeCredential
  scriptUtxo =
    collateralUtxo
      { utxoRef = txOutRefFromTuple (mockTxId, 7)
      , utxoAddress = addressFromValidatorHash GYTestnetPreprod $ scriptHash alwaysSucceedsV3
      , utxoValue = valueFromLovelace 10_000_000
      }

-- | What a test puts into a transaction.
data TxParts = TxParts
  { partsIns :: ![GYTxInDetailed 'PlutusV2]
  , partsOuts :: ![GYTxOut 'PlutusV2]
  , partsRefIns :: !GYUTxOs
  , partsMint :: !(Maybe (GYValue, [(GYBuildScript 'PlutusV2, GYRedeemer)]))
  , partsWdrls :: ![GYTxWdrl 'PlutusV2]
  , partsCerts :: ![GYTxCert 'PlutusV2]
  , partsVotes :: !(GYTxVotingProcedures 'PlutusV2)
  , partsProposals :: ![(GYProposalProcedurePB, GYTxBuildWitness 'PlutusV2)]
  , partsSigners :: !(Set.Set GYPubKeyHash)
  , partsMetadata :: !(Maybe GYTxMetadata)
  , partsValidity :: !(Maybe GYSlot, Maybe GYSlot)
  , partsDonation :: !Natural
  , partsFeatures :: !(GYTxDijkstraFeatures 'PlutusV2)
  , partsConfig :: !(GYTxExtraConfiguration 'PlutusV2)
  }

emptyParts :: TxParts
emptyParts = TxParts mempty mempty mempty Nothing mempty mempty mempty mempty mempty Nothing (Nothing, Nothing) 0 mempty def

-- | Builds the transaction for a wallet with 100 ada.
buildParts :: TxParts -> IO (Either GYBuildTxError GYTxBody)
buildParts = buildPartsWith feeProtocolParams

buildPartsWith :: ApiProtocolParameters -> TxParts -> IO (Either GYBuildTxError GYTxBody)
buildPartsWith params TxParts {partsValidity = (validFrom, validUntil), ..} =
  buildUnsignedTxBody
    (mockBuildTxEnv [valueFromLovelace 100_000_000]) {gyBTxEnvProtocolParams = params, gyBTxEnvExtraConfiguration = partsConfig, gyBTxEnvCollateral = collateralUtxo {utxoValue = valueFromLovelace 5_000_000}}
    GYLargestFirstMultiAsset
    partsIns
    partsOuts
    partsRefIns
    partsMint
    partsWdrls
    partsCerts
    validFrom
    validUntil
    partsSigners
    partsMetadata
    partsVotes
    partsProposals
    partsDonation
    partsFeatures
    []
    mempty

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

mockScriptHash :: GYScriptHash
mockScriptHash = scriptHash alwaysSucceeds

mockAnchor :: GYAnchor
mockAnchor = GYAnchor (unsafeTextToUrl "https://example.com") (hashAnchorData "anchor")

mockAsset :: GYTokenName -> GYAssetClass
mockAsset = GYToken "005eaf690cba88f441494e42f5edce9bd7f595c56f99687e2fa0aad4"

-- | A Plutus V3 script that always succeeds: @(program 1.1.0 (lam ctx (con unit ())))@.
alwaysSucceedsV3 :: GYScript 'PlutusV3
alwaysSucceedsV3 = fromJust $ scriptFromCBOR "46450101002499"

-- | A Plutus V2 script that always succeeds.
alwaysSucceeds :: GYScript 'PlutusV2
alwaysSucceeds = fromJust $ scriptFromCBOR "4e4d01000033222220051200120011"

mockProtocolParams :: ApiProtocolParameters
mockProtocolParams = ConwayProtocolParameters mockConwayParams

mockConwayParams :: Ledger.PParams Ledger.ConwayEra
mockConwayParams =
  Ledger.emptyPParams
    & Ledger.ppCoinsPerUTxOByteL .~ Ledger.CoinPerByte (compactCoinOrError (Ledger.Coin 4_310))
    & Ledger.ppMaxValSizeL .~ 5_000

-- | 'mockProtocolParams' with fees and limits like those of mainnet.
feeProtocolParams :: ApiProtocolParameters
feeProtocolParams = ConwayProtocolParameters feeConwayParams

feeConwayParams :: Ledger.PParams Ledger.ConwayEra
feeConwayParams =
  mockConwayParams
    & Ledger.ppMaxTxSizeL .~ 16_384
    & Ledger.ppTxFeePerByteL .~ Ledger.CoinPerByte (compactCoinOrError (Ledger.Coin 44))
    & Ledger.ppTxFeeFixedL .~ Ledger.Coin 155_381
    & Ledger.ppPricesL .~ Ledger.Prices {prMem = fromJust $ boundRational 0.0577, prSteps = fromJust $ boundRational 0.0000721}
    & Ledger.ppMaxTxExUnitsL .~ Ledger.ExUnits {exUnitsMem = 14_000_000, exUnitsSteps = 10_000_000_000}
    & Ledger.ppCollateralPercentageL .~ 150
    & Ledger.ppCostModelsL .~ Ledger.mkCostModels (Map.singleton Ledger.PlutusV3 v3CostModel)
 where
  v3CostModel = either (error . show) id $ Ledger.mkCostModel Ledger.PlutusV3 $ fromInteger <$> mainnetPlutusV3CostModel

feeDijkstraParams :: Ledger.PParams Ledger.DijkstraEra
feeDijkstraParams =
  Ledger.translateEra' Api.dijkstraGenesisDefaults feeConwayParams
    & Ledger.ppProtocolVersionL .~ Ledger.ProtVer (Ledger.eraProtVerLow @Ledger.DijkstraEra) 0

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
