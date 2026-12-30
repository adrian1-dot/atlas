-- | Tests of the transaction builder against a provider that answers from a list of UTxOs.
module GeniusYield.Test.TxBuilder (
  txBuilderTests,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Slotting.Time (SystemStart (..))
import Control.Exception (try)
import Data.Bifunctor (first)
import Data.Set qualified as Set
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import GeniusYield.Providers.Common (mainnetEraHist)
import GeniusYield.Test.GYTxBody (
  alwaysSucceeds,
  alwaysSucceedsV3,
  buildOwnUtxos,
  feeProtocolParams,
  mockChangeAddress,
  mockTxOutFromLovelace,
 )
import GeniusYield.Transaction.CBOR (simplifyTxCbor)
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
    , testCase "A rebuilt transaction has the same bytes" $ do
        let providers = mockProviders reverse $ utxosFromList wallet
            datum = datumFromPlutusData (42 :: Integer)
            lockedAddress = addressFromValidatorHash GYTestnetPreprod $ scriptHash alwaysSucceedsV3
        body <-
          runGYTxBuilderMonadIO GYTestnetPreprod providers [mockChangeAddress] mockChangeAddress Nothing $
            buildTxBody @'PlutusV3 $
              mustMint (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV3) unitRedeemer "A" 1
                <> mustHaveOutput (mkGYTxOut lockedAddress (valueFromLovelace 5_000_000) datum)
                <> mustHaveOutput (mkGYTxOut lockedAddress (valueFromLovelace 5_000_000) datum) {gyTxOutDatum = Just (datum, GYTxOutUseInlineDatum)}
                <> isInvalidAfter (slotFromApi 1_000)
        GYTxBodyContent era content <- runGYTxQueryMonadIO GYTestnetPreprod providers $ obtainTxBodyContentBuildTx body
        case Exp.makeUnsignedTx era content of
          Left e -> assertFailure $ show e
          Right (Exp.UnsignedTx tx) -> first show (txToHex <$> simplifyTxCbor (GYTx era $ Exp.obtainCommonConstraints era $ Api.ShelleyTx (Api.convert era) tx)) @?= Right (txToHex $ unsignedTx body)
    ]
 where
  wallet = utxosToList $ buildOwnUtxos $ replicate 3 $ valueFromLovelace 100_000_000

  spendWallet =
    runGYTxBuilderMonadIO GYTestnetPreprod (mockProviders id $ utxosFromList wallet) [mockChangeAddress] mockChangeAddress Nothing $
      buildTxBody @'PlutusV2 $
        foldMap (\utxo -> mustHaveInput $ GYTxIn (utxoRef utxo) GYTxInWitnessKey) wallet
          <> mustHaveOutput (mockTxOutFromLovelace 5_000_000)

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
          , gyQueryUtxosAtAddresses' = const $ pure utxos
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
