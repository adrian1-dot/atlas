{- |
Module      : GeniusYield.Transaction.BodyContent
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop

Conversions to the types of "Cardano.Api.Experimental", for every era that we support.

They return 'Nothing' if there is a script that the era does not support, i.e. a Plutus V4 script or a simple script with a guard in the Conway era.
-}
module GeniusYield.Transaction.BodyContent (
  LedgerEra,
  txInToExp,
  txOutToExp,
  utxosToExp,
  outputToLedger,
  mintingWitnessToExp,
  withdrawalWitnessToExp,
  certificateWitnessToExp,
  votingWitnessToExp,
  proposalWitnessToExp,
  proposalToExp,
  guardWitnessToExp,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.AnyScriptWitness qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Base.Bytes (byteArrayFromShortByteString)
import Cardano.Ledger.Alonzo.Core qualified as Ledger (mkPlutusScript)
import Cardano.Ledger.Alonzo.Plutus.Context qualified as Ledger (EraPlutusTxInfo)
import Cardano.Ledger.Alonzo.Scripts qualified as Ledger (fromPlutusScript)
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes (maybeToStrictMaybe)
import Cardano.Ledger.Core qualified as Ledger (fromNativeScript)
import Cardano.Ledger.Plutus.Language qualified as Plutus
import Cardano.Ledger.State qualified as Ledger (UTxO (..))
import Control.Lens ((.~))
import Data.Map.Strict qualified as Map
import Data.Typeable (Typeable)
import GeniusYield.Imports
import GeniusYield.Types.Address
import GeniusYield.Types.BuildScript
import GeniusYield.Types.BuildWitness
import GeniusYield.Types.Datum
import GeniusYield.Types.Governance
import GeniusYield.Types.PlutusVersion
import GeniusYield.Types.Redeemer
import GeniusYield.Types.Script
import GeniusYield.Types.TxIn
import GeniusYield.Types.TxOut
import GeniusYield.Types.TxOutRef
import GeniusYield.Types.UTxO
import GeniusYield.Types.Value

-------------------------------------------------------------------------------
-- Scripts
-------------------------------------------------------------------------------

simpleScriptToLedger :: forall era. Exp.IsEra era => GYSimpleScript -> Maybe (Ledger.NativeScript (LedgerEra era))
simpleScriptToLedger s = case Exp.useEra @era of
  Exp.ConwayEra
    | simpleScriptHasGuard s -> Nothing
    | otherwise -> Just $ Api.toAllegraTimelock $ simpleScriptToApi s
  Exp.DijkstraEra -> Just $ Api.toDijkstraNativeScript $ simpleScriptToApi s

simpleScriptWitnessToExp :: forall era v. Exp.IsEra era => GYBuildSimpleScript v -> Maybe (Exp.SimpleScriptOrReferenceInput (LedgerEra era))
simpleScriptWitnessToExp = \case
  GYBuildSimpleScriptInlined s -> Exp.obtainCommonConstraints (Exp.useEra @era) $ Exp.SScript . Exp.SimpleScript <$> simpleScriptToLedger @era s
  GYBuildSimpleScriptReference ref _ -> Just $ Exp.SReferenceScript $ txOutRefToApi ref

scriptToPlutus :: GYScript v -> Plutus.Plutus lang
scriptToPlutus = Plutus.Plutus . Plutus.PlutusBinary . byteArrayFromShortByteString . scriptToSerialisedScript

-- | Runs the continuation with the ledger's name for the language of the script.
withLanguage :: GYScript v -> (forall lang. (Plutus.PlutusLanguage lang, Typeable lang) => Plutus.SLanguage lang -> r) -> r
withLanguage s k = case scriptVersion s of
  SingPlutusV1 -> k Plutus.SPlutusV1
  SingPlutusV2 -> k Plutus.SPlutusV2
  SingPlutusV3 -> k Plutus.SPlutusV3
  SingPlutusV4 -> k Plutus.SPlutusV4

referenceScriptToLedger :: forall era. Exp.IsEra era => GYAnyScript -> Maybe (Ledger.Script (LedgerEra era))
referenceScriptToLedger = Exp.obtainCommonConstraints (Exp.useEra @era) $ \case
  GYSimpleScript s -> Ledger.fromNativeScript <$> simpleScriptToLedger @era s
  GYPlutusScript s -> withLanguage s $ \(_ :: Plutus.SLanguage lang) ->
    Ledger.fromPlutusScript <$> Ledger.mkPlutusScript (scriptToPlutus @_ @lang s)

plutusScriptWitnessToExp ::
  forall era purpose v r.
  Exp.IsEra era =>
  (forall lang. Plutus.SLanguage lang -> Exp.PlutusScriptDatum lang purpose) ->
  (forall lang. Typeable lang => Plutus.SLanguage lang -> Exp.PlutusScriptWitness lang purpose (LedgerEra era) -> r) ->
  GYBuildPlutusScript v ->
  GYRedeemer ->
  Maybe r
plutusScriptWitnessToExp datum k script redeemer = case script of
  GYBuildPlutusScriptInlined s -> witness s $ \lang ->
    -- Whether the script can be decoded shows when it runs.
    Exp.PScript $ Exp.PlutusScriptInEra $ Plutus.decodePlutusRunnable (Ledger.eraProtVerHigh @(LedgerEra era)) $ asLanguage lang $ scriptToPlutus s
  GYBuildPlutusScriptReference ref s -> witness s $ \_ -> Exp.PReferenceScript $ txOutRefToApi ref
 where
  asLanguage :: Plutus.SLanguage lang -> Plutus.Plutus lang -> Plutus.Plutus lang
  asLanguage _ = id

  witness ::
    GYScript u ->
    (forall lang. (Plutus.PlutusLanguage lang, Ledger.EraPlutusTxInfo lang (LedgerEra era)) => Plutus.SLanguage lang -> Exp.PlutusScriptOrReferenceInput lang (LedgerEra era)) ->
    Maybe r
  witness s toScript = Exp.obtainCommonConstraints (Exp.useEra @era) $ withLanguage s $ \lang -> do
    Exp.PlutusLangInEra _ <- Exp.plutusLangInEra @era lang
    Just $ k lang $ Exp.PlutusScriptWitness lang (toScript lang) (datum lang) (redeemerToApi redeemer) (Api.ExecutionUnits 0 0)

-------------------------------------------------------------------------------
-- Witnesses
-------------------------------------------------------------------------------

mintingWitnessToExp :: forall era v. Exp.IsEra era => GYBuildScript v -> GYRedeemer -> Maybe (Exp.AnyScriptWitness (LedgerEra era))
mintingWitnessToExp (GYBuildSimpleScript s) _ = Exp.AnyScriptWitnessSimple <$> simpleScriptWitnessToExp @era s
mintingWitnessToExp (GYBuildPlutusScript s) redeemer =
  plutusScriptWitnessToExp @era (const Exp.NoScriptDatum) (const $ Exp.AnyScriptWitnessPlutus . Exp.AnyPlutusMintingScriptWitness) s redeemer

-- | Guards run as Plutus V4 or as simple scripts only.
guardWitnessToExp :: forall era v. Exp.IsEra era => GYBuildScript v -> GYRedeemer -> Maybe (Exp.ScriptGuardWitness (LedgerEra era))
guardWitnessToExp (GYBuildSimpleScript s) _ = Exp.NativeGuardWitness <$> simpleScriptWitnessToExp @era s
guardWitnessToExp (GYBuildPlutusScript s) redeemer =
  join $
    plutusScriptWitnessToExp @era @Exp.GuardingScript
      (const Exp.NoScriptDatum)
      ( \lang witness -> case lang of
          Plutus.SPlutusV4 -> Just $ Exp.PlutusGuardWitness witness
          _olderVersion -> Nothing
      )
      s
      redeemer

buildWitnessToExp ::
  forall era purpose v.
  Exp.IsEra era =>
  (forall lang. Typeable lang => Exp.PlutusScriptWitness lang purpose (LedgerEra era) -> Exp.AnyPlutusScriptWitness lang purpose (LedgerEra era)) ->
  GYTxBuildWitness v ->
  Maybe (Exp.AnyWitness (LedgerEra era))
buildWitnessToExp forPurpose = \case
  GYTxBuildWitnessKey -> Just Exp.AnyKeyWitnessPlaceholder
  GYTxBuildWitnessSimpleScript s -> Exp.AnySimpleScriptWitness <$> simpleScriptWitnessToExp @era s
  GYTxBuildWitnessPlutusScript s redeemer ->
    plutusScriptWitnessToExp @era (const Exp.NoScriptDatum) (const $ Exp.AnyPlutusScriptWitness . forPurpose) s redeemer

withdrawalWitnessToExp, certificateWitnessToExp, votingWitnessToExp, proposalWitnessToExp :: forall era v. Exp.IsEra era => GYTxBuildWitness v -> Maybe (Exp.AnyWitness (LedgerEra era))
withdrawalWitnessToExp = buildWitnessToExp @era Exp.AnyPlutusWithdrawingScriptWitness
certificateWitnessToExp = buildWitnessToExp @era Exp.AnyPlutusCertifyingScriptWitness
votingWitnessToExp = buildWitnessToExp @era Exp.AnyPlutusVotingScriptWitness
proposalWitnessToExp = buildWitnessToExp @era Exp.AnyPlutusProposingScriptWitness

proposalToExp :: forall era. Exp.IsEra era => GYProposalProcedure -> Ledger.ProposalProcedure (LedgerEra era)
proposalToExp = case Exp.useEra @era of
  Exp.ConwayEra -> propProcToLedger
  Exp.DijkstraEra -> propProcToDijkstraLedger

-------------------------------------------------------------------------------
-- Inputs and outputs
-------------------------------------------------------------------------------

txInToExp ::
  forall era v.
  Exp.IsEra era =>
  -- | Does the input have an inline datum?
  Bool ->
  GYTxIn v ->
  Maybe (Api.TxIn, Exp.AnyWitness (LedgerEra era))
txInToExp hasInlineDatum (GYTxIn ref wit) =
  (txOutRefToApi ref,) <$> case wit of
    GYTxInWitnessKey -> Just Exp.AnyKeyWitnessPlaceholder
    GYTxInWitnessSimpleScript s -> Exp.AnySimpleScriptWitness <$> simpleScriptWitnessToExp @era s
    GYTxInWitnessScript s mdatum redeemer ->
      plutusScriptWitnessToExp @era
        ( \lang ->
            if hasInlineDatum
              then Exp.InlineDatum
              else maybe Exp.NoScriptDatum (Exp.mkSpendingScriptDatum lang . datumToApi') mdatum
        )
        (\lang -> Exp.AnyPlutusScriptWitness . Exp.AnyPlutusSpendingScriptWitness . Exp.createPlutusSpendingScriptWitness lang)
        s
        redeemer

-- | The output, and its datum if that has to be in the witnesses of the transaction.
txOutToExp :: forall era v. Exp.IsEra era => GYTxOut v -> Maybe (Exp.TxOut (LedgerEra era), Map Ledger.DataHash (Ledger.Data (LedgerEra era)))
txOutToExp GYTxOut {..} = Exp.obtainCommonConstraints (Exp.useEra @era) $ do
  let datum = second (\case GYTxOutUseInlineDatum -> True; GYTxOutDontUseInlineDatum -> False) <$> gyTxOutDatum
      outDatum = case datum of
        Nothing -> GYOutDatumNone
        Just (d, True) -> GYOutDatumInline d
        Just (d, False) -> GYOutDatumHash $ hashDatum d
      supplemental = case datum of
        Just (d, False) -> let d' = Api.toAlonzoData $ datumToApi' d in Map.singleton (Ledger.hashData d') d'
        _ -> mempty
  out <- outputToLedger @era gyTxOutAddress gyTxOutValue outDatum gyTxOutRefS
  Just (Exp.TxOut out, supplemental)

utxosToExp :: forall era. Exp.IsEra era => GYUTxOs -> Maybe (Ledger.UTxO (LedgerEra era))
utxosToExp utxos =
  Ledger.UTxO . Map.fromList
    <$> forM
      (utxosToList utxos)
      (\GYUTxO {..} -> (Api.toShelleyTxIn $ txOutRefToApi utxoRef,) <$> outputToLedger @era utxoAddress utxoValue utxoOutDatum utxoRefScript)

outputToLedger :: forall era. Exp.IsEra era => GYAddress -> GYValue -> GYOutDatum -> Maybe GYAnyScript -> Maybe (Ledger.TxOut (LedgerEra era))
outputToLedger addr value datum mscript = Exp.obtainCommonConstraints (Exp.useEra @era) $ do
  script <- traverse (referenceScriptToLedger @era) mscript
  Just $
    Ledger.mkBasicTxOut (Api.toShelleyAddr $ addressToApi' addr) (Api.toMaryValue $ valueToApi value)
      & Ledger.datumTxOutL
      .~ ( case datum of
             GYOutDatumNone -> Ledger.NoDatum
             GYOutDatumHash h -> let Api.ScriptDataHash h' = datumHashToApi h in Ledger.DatumHash h'
             GYOutDatumInline d -> Ledger.Datum $ Ledger.dataToBinaryData $ Api.toAlonzoData $ datumToApi' d
         )
        & Ledger.referenceScriptTxOutL
      .~ maybeToStrictMaybe script
