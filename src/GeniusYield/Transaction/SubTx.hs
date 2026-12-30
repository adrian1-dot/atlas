{- |
Module      : GeniusYield.Transaction.SubTx
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop

What building a transaction with inner transactions needs from the ledger.
-}
module GeniusYield.Transaction.SubTx (
  makeSubTxBody,
  subTxRunsPlutus,
  subTxRegisteredPools,
  subTxsBalance,
  subTxExecutionUnits,
  carriedScripts,
  withoutScripts,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Alonzo.PParams qualified as Ledger
import Cardano.Ledger.Alonzo.Plutus.Context qualified as Ledger
import Cardano.Ledger.Alonzo.Plutus.TxInfo qualified as Ledger (mkPlutusWithContext)
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.Dijkstra.Tx qualified as Ledger
import Cardano.Ledger.Dijkstra.TxBody qualified as Ledger
import Cardano.Ledger.Plutus.Evaluate qualified as Ledger
import Cardano.Ledger.Plutus.Language qualified as Ledger
import Cardano.Ledger.Plutus.TxInfo qualified as Ledger (exBudgetToExUnits)
import Cardano.Ledger.Shelley.API.Mempool qualified as Ledger (ApplyTx (mkStAnnTx))
import Cardano.Slotting.Time (SystemStart)
import Control.Lens ((%~), (.~), (^.))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC.IsList (IsList (fromList, toList))
import PlutusLedgerApi.Common qualified as Plutus (VerboseMode (Verbose))

import GeniusYield.Imports hiding (toList)
import GeniusYield.Types

type Dijkstra = LedgerEra Exp.DijkstraEra

-- | Drops what only the outermost transaction can have: fee and collateral. Keys that must sign become guards, as in an outer transaction.
toSubTxContent :: Exp.TxBodyContent era -> Exp.SubTxBodyContent era
toSubTxContent content =
  Exp.defaultSubTxBodyContent
    { Exp.subTxIns = Exp.txIns content
    , Exp.subTxInsReference = Exp.txInsReference content
    , Exp.subTxOuts = Exp.txOuts content
    , Exp.subTxValidityLowerBound = Exp.txValidityLowerBound content
    , Exp.subTxValidityUpperBound = Exp.txValidityUpperBound content
    , Exp.subTxMetadata = Exp.txMetadata content
    , Exp.subTxAuxScripts = Exp.txAuxScripts content
    , Exp.subTxProtocolParams = Exp.txProtocolParams content
    , Exp.subTxWithdrawals = Exp.txWithdrawals content
    , Exp.subTxCertificates = Exp.txCertificates content
    , Exp.subTxMintValue = Exp.txMintValue content
    , Exp.subTxProposalProcedures = Exp.txProposalProcedures content
    , Exp.subTxVotingProcedures = Exp.txVotingProcedures content
    , Exp.subTxCurrentTreasuryValue = Exp.txCurrentTreasuryValue content
    , Exp.subTxTreasuryDonation = Exp.txTreasuryDonation content
    , Exp.subTxSupplementalDatums = Exp.txSupplementalDatums content
    , Exp.subTxGuards = guards
    , Exp.subTxRequiredTopLevelGuards = Exp.txRequiredTopLevelGuards content
    , Exp.subTxDirectDeposits = Exp.txDirectDeposits content
    , Exp.subTxAccountBalanceIntervals = Exp.txAccountBalanceIntervals content
    }
 where
  existing = toList $ Exp.txGuards content
  Exp.TxExtraKeyWitnesses signers = Exp.txExtraKeyWits content
  -- They come last, so that redeemers keep their positions.
  guards = fromList $ existing <> [(key, Nothing) | key <- Set.toList $ Set.fromList $ Ledger.KeyHashObj . pubKeyHashToLedger . pubKeyHashFromApi <$> signers, key `notElem` map fst existing]

makeSubTxBody :: Exp.TxBodyContent Dijkstra -> Either (Exp.TxBodyErrorAutoBalance Dijkstra) Exp.UnsignedSubTx
makeSubTxBody = first Exp.TxBodyErrorMakeUnsignedTx . Exp.makeUnsignedSubTx . toSubTxContent

subTxRunsPlutus :: GYSubTx -> Bool
subTxRunsPlutus (subTxToApi -> Exp.SignedSubTx tx) = not $ Map.null $ Ledger.unRedeemers $ tx ^. Ledger.witsTxL . Ledger.rdmrsTxWitsL

subTxRegisteredPools :: GYSubTx -> Set (Api.Hash Api.StakePoolKey)
subTxRegisteredPools tx = Set.fromList [Api.StakePoolKeyHash $ Ledger.sppId pool | Exp.Certificate (Ledger.RegPoolTxCert pool) <- Exp.getSubTxCertificates $ subTxToApi tx]

-- | A transaction with nothing but these inner ones.
carrying :: [Ledger.Tx Ledger.SubTx Dijkstra] -> Ledger.Tx Ledger.TopTx Dijkstra
carrying subTxs = Ledger.mkBasicTx $ Ledger.mkBasicTxBody & Ledger.subTransactionsTxBodyL .~ fromList subTxs

-- | What the inner transactions together leave over. Negative amounts are missing.
subTxsBalance :: Ledger.PParams Dijkstra -> Set (Api.Hash Api.StakePoolKey) -> Ledger.UTxO Dijkstra -> [Ledger.Tx Ledger.SubTx Dijkstra] -> GYValue
subTxsBalance pp pools utxos subTxs =
  valueFromApi $
    Api.fromMaryValue $
      Ledger.evalBalanceTxBody pp (const Nothing) ((`Set.member` pools) . Api.StakePoolKeyHash) utxos (carrying subTxs ^. Ledger.bodyTxL)

{- | The budgets that the scripts of an inner transaction need. They are part of what its owner signs, so whoever builds the outer transaction can not calculate them.

This runs every script the way the ledger does, with the maximum budget of a transaction. A script sees the position of its transaction in the bundle, which is not known yet, so here it is the first one.
-}
subTxExecutionUnits ::
  SystemStart ->
  Api.EraHistory ->
  Ledger.PParams Dijkstra ->
  Ledger.UTxO Dijkstra ->
  Exp.UnsignedSubTx ->
  Either (Exp.TxBodyErrorAutoBalance Dijkstra) (Map Api.ScriptWitnessIndex Api.ExecutionUnits)
subTxExecutionUnits ss eh pp utxos (Exp.UnsignedSubTx tx)
  | Map.null failures = Right units
  | otherwise = Left $ Exp.TxBodyScriptExecutionError $ Map.toList failures
 where
  Api.LedgerEpochInfo epochInfo = Api.toLedgerEpochInfo eh
  maxBudget = pp ^. Ledger.ppMaxTxExUnitsL
  redeemers = Ledger.unRedeemers $ tx ^. Ledger.witsTxL . Ledger.rdmrsTxWitsL

  -- A redeemer whose script is not there has no result.
  (failures, units) = Map.mapEither id $ results <> Map.fromList [(ix, Left $ Api.ScriptErrorRedeemerPointsToUnknownScriptHash ix) | ix <- toIndex <$> Map.keys redeemers]

  toIndex = Api.toScriptIndex Api.AlonzoEraOnwardsDijkstra

  results =
    Map.fromList
      [ (toIndex ix, run purpose runnable info result redeemer)
      | Ledger.DijkstraStAnnSubTx {dsastLedgerTxInfo = info, dsastTxInfoResult = result} <- Ledger.dsattSubTransactions $ Ledger.mkStAnnTx @Dijkstra epochInfo ss pp utxos mempty $ carrying [tx]
      , (purpose, runnable) <- Ledger.ltiScriptsUsed info
      , let ix = Ledger.hoistPlutusPurpose Ledger.toAsIx purpose
      , Just (redeemer, _) <- [Map.lookup ix redeemers]
      ]

  run purpose runnable@(Ledger.SupportedPlutusRunnable script) info result redeemer = do
    let language = Ledger.plutusLanguage script
    costModel <- maybe (Left $ Api.ScriptErrorMissingCostModel language) Right $ Map.lookup language $ Ledger.costModelsValid $ pp ^. Ledger.ppCostModelsL
    context <- first (Api.ScriptErrorTranslationError @Exp.DijkstraEra) $ Ledger.mkPlutusWithContext runnable purpose info result redeemer maxBudget costModel
    case Ledger.evaluatePlutusWithContext Plutus.Verbose context of
      (logs, Left err) -> Left $ Api.ScriptErrorEvaluationFailed $ Api.DebugPlutusFailure err context maxBudget logs
      (_, Right used) -> maybe (Left Api.ScriptErrorExecutionUnitsOverflow) (Right . Api.fromAlonzoExUnits) $ Ledger.exBudgetToExUnits used

{- | The hashes of the scripts that a transaction does not need in its witnesses, because its inputs, reference inputs or outputs carry them.

Only the Dijkstra ledger takes scripts from outputs.
-}
carriedScripts :: forall era level. Exp.Era era -> Bool -> GYUTxOs -> Ledger.Tx level (LedgerEra era) -> Set Ledger.ScriptHash
carriedScripts era fromOutputs utxos tx =
  Exp.obtainCommonConstraints era $
    let body = tx ^. Ledger.bodyTxL @(LedgerEra era) @level
        available = (body ^. Ledger.inputsTxBodyL) <> (body ^. Ledger.referenceInputsTxBodyL)
        referenced = Set.fromList [scriptHashToLedger $ hashAnyScript s | GYUTxO {utxoRef, utxoRefScript = Just s} <- utxosToList utxos, Api.toShelleyTxIn (txOutRefToApi utxoRef) `Set.member` available]
        created
          | fromOutputs = Set.fromList [Ledger.hashScript s | out <- toList $ body ^. Ledger.outputsTxBodyL, Ledger.SJust s <- [out ^. Ledger.referenceScriptTxOutL]]
          | otherwise = mempty
     in referenced <> created

-- | Removes scripts from the witnesses. They are not part of what is signed.
withoutScripts :: forall era level. Exp.Era era -> Set Ledger.ScriptHash -> Ledger.Tx level (LedgerEra era) -> Ledger.Tx level (LedgerEra era)
withoutScripts era hashes tx =
  Exp.obtainCommonConstraints era $
    if Set.disjoint hashes $ Map.keysSet $ tx ^. Ledger.witsTxL . Ledger.scriptTxWitsL
      then tx
      else tx & Ledger.witsTxL . Ledger.scriptTxWitsL %~ (`Map.withoutKeys` hashes)
