-- | Tests of the transaction builder against a provider that answers from a list of UTxOs.
module GeniusYield.Test.TxBuilder (
  txBuilderTests,
  mockProviders,
  withParams,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger (Prices (..))
import Cardano.Ledger.Api (ppTxFeeFixedL, ppTxFeePerByteL)
import Cardano.Ledger.Credential qualified as Ledger
import Cardano.Slotting.Time (SystemStart (..))
import Control.Concurrent (threadDelay)
import Control.Exception (try)
import Control.Lens ((.~))
import Data.Bifunctor (first)
import Data.Default (def)
import Data.Function ((&))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import GHC.Exts (IsList (fromList, toList))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import GeniusYield.Providers.Common (mainnetEraHist)
import GeniusYield.Test.GYTxBody (
  alwaysSucceeds,
  alwaysSucceedsV3,
  alwaysSucceedsV4,
  buildOwnUtxos,
  feeConwayParams,
  feeDijkstraParams,
  feeProtocolParams,
  mockChangeAddress,
  mockOutAddress,
  mockTxId,
  mockTxOutFromLovelace,
 )
import GeniusYield.Transaction.CBOR (simplifyTxCbor)
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
import GeniusYield.TxBuilder
import GeniusYield.Types

txBuilderTests :: TestTree
txBuilderTests =
  testGroup
    "TxBuilder"
    [ testCase "A UTxO that is locked by a script is not used as collateral" $ do
        let lockedAddress = addressFromValidatorHash GYTestnetPreprod $ scriptHash alwaysSucceeds
            utxos = utxosFromList [utxo {utxoAddress = lockedAddress} | utxo <- wallet]
            mint = mustMint @'PlutusV2 (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceeds) unitRedeemer "A" 1
        res <- try $ runGYTxBuilderMonadIO GYTestnetPreprod (mockProviders id utxos) [lockedAddress] lockedAddress Nothing $ buildTxBody mint
        case res of
          Left (GYBuildTxException GYBuildTxNoSuitableCollateral) -> pure ()
          other -> assertFailure $ "Expected GYBuildTxNoSuitableCollateral, but got " <> show other
    , testCase "Without fees, a wallet can pay everything that it has" $ do
        let free =
              feeConwayParams
                & ppTxFeePerByteL .~ CoinPerByte mempty
                & ppTxFeeFixedL .~ mempty
                & ppPricesL .~ Prices minBound minBound
            everything = foldMap utxoValue wallet
            payWith params =
              runGYTxBuilderMonadIO GYTestnetPreprod (withParams (ConwayProtocolParameters params) $ mockProviders id $ utxosFromList wallet) [mockChangeAddress] mockChangeAddress Nothing $
                buildTxBody $
                  mustHaveOutput @'PlutusV2 $
                    mkGYTxOutNoDatum mockOutAddress everything
        body <- payWith free
        txBodyFee body @?= 0
        map utxoValue (utxosToList $ txBodyUTxOs body) @?= [everything]
        try (payWith feeConwayParams) >>= \case
          Left (GYBuildTxException _) -> pure ()
          other -> assertFailure $ "Expected an error, but got " <> show other
    , testCase "A transaction is rebuilt with its own order of inputs" $ do
        body <- spendWallet
        let providers = mockProviders reverse $ utxosFromList wallet
        GYTxBodyContent _ content <- runGYTxQueryMonadIO GYTestnetPreprod providers $ obtainTxBodyContentBuildTx body
        map (txOutRefFromApi . fst) (Exp.txIns content) @?= txBodyTxIns body
    , testCase "A transaction is not rebuilt when one of its inputs is missing" $ do
        body <- spendWallet
        let missing = utxoRef $ head wallet
            providers = mockProviders id $ utxosFromList $ tail wallet
        res <- try $ runGYTxQueryMonadIO GYTestnetPreprod providers $ obtainTxBodyContentBuildTx body
        case res of
          Left (GYQueryUTxOException (GYNoUtxoAtRef ref)) -> ref @?= missing
          Left e -> assertFailure $ "Unexpected error: " <> show e
          Right (GYTxBodyContent _ content) -> assertFailure $ "Expected an error, but got " <> show (Exp.txIns content)
    , rebuildsTheSameBytes "Conway" feeProtocolParams def v3Skeleton
    , rebuildsTheSameBytes "Dijkstra" (DijkstraProtocolParameters feeDijkstraParams) def {gytxecEra = GYDijkstra} v3Skeleton
    , rebuildsTheSameBytes "guards, a direct deposit and an account balance" (DijkstraProtocolParameters feeDijkstraParams) def {gytxecEra = GYDijkstra} dijkstraSkeleton
    , rebuildsTheSameBytes "a key guard before a guard by reference" (DijkstraProtocolParameters feeDijkstraParams) def {gytxecEra = GYDijkstra, gytxecPreBodyContentMapper = const keyGuardFirst} $
        mustBeGuardedBy @'PlutusV4 (GYBuildPlutusScript $ GYBuildPlutusScriptReference (utxoRef referenceUtxo) alwaysSucceedsV4) (redeemerFromPlutusData (42 :: Integer))
    , rebuildsTheSameBytes "a simple script that asks for a guard" (DijkstraProtocolParameters feeDijkstraParams) def {gytxecEra = GYDijkstra} $
        mustMint @'PlutusV4 (GYBuildSimpleScript $ GYBuildSimpleScriptInlined $ RequireGuard $ GYPaymentCredentialByScript $ scriptHash alwaysSucceedsV4) unitRedeemer "A" 1
          <> mustBeGuardedBy (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV4) unitRedeemer
    , testCase "Parameters from before the first block of an epoch are not kept" $ do
        now <- getCurrentTime
        let eraHist = Api.EraHistory mainnetEraHist
            configFrom time = either error id $ makeSlotConfig (SystemStart time) eraHist
            startOfEpoch = epochToBeginSlotPure (configFrom $ posixSecondsToUTCTime 0) $ GYEpochNo 500
            -- The epoch began ten seconds ago.
            start = posixSecondsToUTCTime $ utcTimeToPOSIXSeconds now - 10 - timeToPOSIX (slotToBeginTimePure (configFrom $ posixSecondsToUTCTime 0) startOfEpoch)
            dijkstraParams = DijkstraProtocolParameters feeDijkstraParams
        tip <- newIORef $ unsafeSlotFromInteger $ slotToInteger startOfEpoch - 100
        source <- newIORef feeProtocolParams
        getParameters <- makeGetParameters (readIORef source) (pure $ SystemStart start) (pure eraHist) (readIORef tip)
        gyGetProtocolParameters' getParameters >>= (@?= feeProtocolParams)
        writeIORef source dijkstraParams
        writeIORef tip startOfEpoch
        -- They are kept for a second, and the cache looks at the clock once a second.
        threadDelay 2_500_000
        gyGetProtocolParameters' getParameters >>= (@?= dijkstraParams)
        -- From the first block on, the answer is kept.
        writeIORef source feeProtocolParams
        threadDelay 2_500_000
        gyGetProtocolParameters' getParameters >>= (@?= dijkstraParams)
    ]
 where
  wallet = utxosToList $ buildOwnUtxos $ replicate 3 $ valueFromLovelace 100_000_000

  signer = fromJust $ addressToPubKeyHash mockChangeAddress

  referenceUtxo = (head wallet) {utxoRef = txOutRefFromTuple (mockTxId, 99), utxoRefScript = Just $ GYPlutusScript alwaysSucceedsV4}

  -- We put scripts first, but transactions of others may not.
  keyGuardFirst :: Exp.TxBodyContent era -> Exp.TxBodyContent era
  keyGuardFirst content = content & Exp.setTxGuards (fromList $ (Ledger.KeyHashObj $ pubKeyHashToLedger signer, Nothing) : toList (Exp.txGuards content))

  v3Skeleton :: GYTxSkeleton 'PlutusV3
  v3Skeleton =
    mustMint (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV3) unitRedeemer "A" 1
      <> mustHaveOutput (mkGYTxOut lockedAddress (valueFromLovelace 5_000_000) datum)
      <> mustHaveOutput (mkGYTxOut lockedAddress (valueFromLovelace 5_000_000) datum) {gyTxOutDatum = Just (datum, GYTxOutUseInlineDatum)}
      <> isInvalidAfter (slotFromApi 1_000)
      <> mustBeSignedBy signer
   where
    datum = datumFromPlutusData (42 :: Integer)
    lockedAddress = addressFromValidatorHash GYTestnetPreprod $ scriptHash alwaysSucceedsV3

  dijkstraSkeleton :: GYTxSkeleton 'PlutusV4
  dijkstraSkeleton =
    mustBeGuardedBy (GYBuildSimpleScript $ GYBuildSimpleScriptInlined $ RequireSignature $ fromPubKeyHash signer) unitRedeemer
      <> mustBeGuardedBy (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV4) (redeemerFromPlutusData (42 :: Integer))
      <> mustBeSignedBy signer
      <> mustHaveDirectDeposit account 3_000_000
      <> mustHaveAccountBalance account (accountBalanceBelow 5_000_000)
   where
    account = stakeAddressFromCredential GYTestnetPreprod $ GYStakeCredentialByScript $ scriptHash alwaysSucceedsV4

  rebuildsTheSameBytes name params config skeleton =
    testCase ("A rebuilt transaction has the same bytes: " <> name) $ do
      let providers = withParams params $ mockProviders reverse $ utxosFromList $ referenceUtxo : wallet
      body <-
        runGYTxBuilderMonadIO GYTestnetPreprod providers [mockChangeAddress] mockChangeAddress Nothing $
          buildTxBodyWithExtraConfiguration config skeleton
      GYTxBodyContent era content <- runGYTxQueryMonadIO GYTestnetPreprod providers $ obtainTxBodyContentBuildTx body
      case Exp.makeUnsignedTx era content of
        Left e -> assertFailure $ show e
        Right (Exp.UnsignedTx tx) -> first show (txToHex <$> simplifyTxCbor (GYTx era $ Exp.obtainCommonConstraints era $ Api.ShelleyTx (Api.convert era) tx)) @?= Right (txToHex $ unsignedTx body)

  spendWallet =
    runGYTxBuilderMonadIO GYTestnetPreprod (mockProviders id $ utxosFromList wallet) [mockChangeAddress] mockChangeAddress Nothing $
      buildTxBody @'PlutusV2 $
        foldMap (\utxo -> mustHaveInput $ GYTxIn (utxoRef utxo) GYTxInWitnessKey) wallet
          <> mustHaveOutput (mockTxOutFromLovelace 5_000_000)

withParams :: ApiProtocolParameters -> GYProviders -> GYProviders
withParams params providers = providers {gyGetParameters = (gyGetParameters providers) {gyGetProtocolParameters' = pure params}}

-- | A provider that knows the given UTxOs. The function sets the order in which it returns UTxOs with their datums.
mockProviders :: (forall a. [a] -> [a]) -> GYUTxOs -> GYProviders
mockProviders order utxos =
  GYProviders
    { gyLookupDatum = const $ pure Nothing
    , gySubmitTx = unused
    , gyAwaitTxConfirmed = \_ _ -> unused ()
    , gySlotActions =
        GYSlotActions
          { gyGetSlotOfCurrentBlock' = pure $ slotFromWord64 0
          , gyWaitForNextBlock' = unused ()
          , gyWaitUntilSlot' = unused
          }
    , gyGetParameters =
        GYGetParameters
          { gyGetProtocolParameters' = pure feeProtocolParams
          , gyGetSystemStart' = pure $ SystemStart $ posixSecondsToUTCTime 0
          , gyGetEraHistory' = pure $ Api.EraHistory mainnetEraHist
          , gyGetSlotConfig' = pure $ simpleSlotConfig (posixSecondsToUTCTime 0) 1
          }
    , gyQueryUTxO =
        GYQueryUTxO
          { gyQueryUtxosAtTxOutRefs' = pure . atRefs
          , gyQueryUtxosAtTxOutRefsWithDatums' = Just $ \refs -> pure $ order [(utxo, Nothing) | utxo <- utxosToList $ atRefs refs]
          , gyQueryUtxoAtTxOutRef' = pure . (`utxosLookup` utxos)
          , gyQueryUtxoRefsAtAddress' = unused
          , gyQueryUtxosAtAddress' = \_ _ -> pure utxos
          , gyQueryUtxosWithAsset' = unused
          , gyQueryUtxosAtAddressWithDatums' = Nothing
          , gyQueryUtxosAtAddresses' = \addrs -> pure $ filterUTxOs ((`elem` addrs) . utxoAddress) utxos
          , gyQueryUtxosAtAddressesWithDatums' = Nothing
          , gyQueryUtxosAtPaymentCredential' = \_ _ -> unused ()
          , gyQueryUtxosAtPaymentCredWithDatums' = Nothing
          , gyQueryUtxosAtPaymentCredentials' = unused
          , gyQueryUtxosAtPaymentCredsWithDatums' = Nothing
          }
    , gyGetStakeAddressInfo = unused
    , gyGetGovState = unused ()
    , gyGetDRepState = unused
    , gyGetDRepsState = unused
    , gyLog' = GYLogConfiguration mempty mempty $ Right $ GYRawLog unitRawLogger $ pure ()
    , gyGetStakePools = pure mempty
    , gyGetConstitution = unused ()
    , gyGetProposals = unused
    , gyGetMempoolTxs = unused ()
    }
 where
  atRefs refs = filterUTxOs ((`Set.member` Set.fromList refs) . utxoRef) utxos

  unused :: a -> IO b
  unused _ = assertFailure "The test should not need this."
