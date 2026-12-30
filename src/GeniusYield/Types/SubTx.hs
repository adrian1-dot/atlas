{- |
Module      : GeniusYield.Types.SubTx
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop

Transactions that another transaction carries, see [CIP-0118](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0118). They cannot be submitted alone.
-}
module GeniusYield.Types.SubTx (
  -- * Types
  GYSubTxBody,
  GYSubTx,
  subTxBodyFromApi,
  subTxBodyToApi,
  subTxFromApi,
  subTxToApi,

  -- * Signing
  signGYSubTxBody,
  signGYSubTxBody',
  signGYSubTx,
  signGYSubTx',
  appendWitnessGYSubTx,
  mergeSubTxs,

  -- * Serialisation
  subTxBodyToCBOR,
  subTxBodyFromCBOR,
  subTxBodyToHex,
  subTxBodyFromHex,
  subTxToCBOR,
  subTxFromCBOR,
  subTxToHex,
  subTxFromHex,

  -- * Content
  unsignedSubTx,
  subTxId,
  subTxTxIns,
  subTxTxInsReference,
  subTxUTxOs,
  subTxUTxOsWithDatums,
  subTxMintValue,
  subTxValidityRange,
  subTxTopLevelGuards,

  -- * Guards for the transaction that carries it
  GYTopLevelGuard (..),
  topLevelGuardToLedger,

  -- * Transactions that carry others
  txBodySubTxs,
  txBodyAllTxIns,
  txBodyAllUTxOs,
  txBodyAllUTxOsWithDatums,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Ledger.Alonzo.Scripts qualified as Ledger (AlonzoEraScript)
import Cardano.Ledger.Alonzo.TxWits (addrAlonzoTxWitsL, bootAddrAlonzoTxWitsL)
import Cardano.Ledger.BaseTypes qualified as Ledger (StrictMaybe (..))
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.Credential qualified as Ledger
import Cardano.Ledger.Dijkstra.TxBody qualified as Ledger (DijkstraEraTxBody (subTransactionsTxBodyL))
import Cardano.Ledger.Keys qualified as Ledger
import Cardano.Ledger.Plutus.Data qualified as Ledger (Data)
import Control.Lens ((%~), (.~), (^.))
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as BS16
import Data.ByteString.Char8 qualified as BS8
import Data.Foldable (toList)
import Data.List (partition)
import Data.Map.Strict qualified as Map

import GeniusYield.Imports hiding (toList)
import GeniusYield.Types.Datum (GYDatum, datumFromApi', datumToApi')
import GeniusYield.Types.Key (GYSomeSigningKey (GYSomeSigningKey))
import GeniusYield.Types.Key.Class (ToShelleyWitnessSigningKey, toShelleyWitnessSigningKey)
import GeniusYield.Types.PubKeyHash
import GeniusYield.Types.Script (GYScriptHash, scriptHashFromLedger, scriptHashToLedger)
import GeniusYield.Types.Slot
import GeniusYield.Types.Tx
import GeniusYield.Types.TxBody
import GeniusYield.Types.TxOutRef
import GeniusYield.Types.UTxO
import GeniusYield.Types.Value

-- | An inner transaction before its owner signs it.
newtype GYSubTxBody = GYSubTxBody Exp.UnsignedSubTx
  deriving newtype (Eq, Show)

-- | A signed inner transaction, ready to be carried by another transaction.
newtype GYSubTx = GYSubTx Exp.SignedSubTx
  deriving newtype (Eq, Show)

subTxBodyFromApi :: Exp.UnsignedSubTx -> GYSubTxBody
subTxBodyFromApi = GYSubTxBody

subTxBodyToApi :: GYSubTxBody -> Exp.UnsignedSubTx
subTxBodyToApi (GYSubTxBody body) = body

subTxFromApi :: Exp.SignedSubTx -> GYSubTx
subTxFromApi = GYSubTx

subTxToApi :: GYSubTx -> Exp.SignedSubTx
subTxToApi (GYSubTx tx) = tx

-------------------------------------------------------------------------------
-- Signing
-------------------------------------------------------------------------------

signGYSubTxBody :: ToShelleyWitnessSigningKey a => GYSubTxBody -> [a] -> GYSubTx
signGYSubTxBody body = signGYSubTx $ unsignedSubTx body

-- | Like 'signGYSubTxBody', for keys of different types.
signGYSubTxBody' :: GYSubTxBody -> [GYSomeSigningKey] -> GYSubTx
signGYSubTxBody' body = signGYSubTx' $ unsignedSubTx body

-- | Adds signatures to the ones that are already there.
signGYSubTx :: ToShelleyWitnessSigningKey a => GYSubTx -> [a] -> GYSubTx
signGYSubTx tx = signWith tx . map toShelleyWitnessSigningKey

-- | Like 'signGYSubTx', for keys of different types.
signGYSubTx' :: GYSubTx -> [GYSomeSigningKey] -> GYSubTx
signGYSubTx' tx skeys = signWith tx [toShelleyWitnessSigningKey skey | GYSomeSigningKey skey <- skeys]

signWith :: GYSubTx -> [Api.ShelleyWitnessSigningKey] -> GYSubTx
signWith (GYSubTx (Exp.SignedSubTx tx)) skeys =
  let body = Exp.UnsignedSubTx tx
   in GYSubTx $ Exp.signSubTx [] (Exp.makeSubTxKeyWitness body <$> skeys) body

-- | Adds the signatures that a wallet returned to the ones that are already there.
appendWitnessGYSubTx :: GYTxWitness -> GYSubTx -> GYSubTx
appendWitnessGYSubTx (txWitToLedger -> wits) (GYSubTx (Exp.SignedSubTx tx)) =
  GYSubTx $
    Exp.SignedSubTx $
      tx
        & Ledger.witsTxL
        . Ledger.addrTxWitsL
        %~ (<> wits ^. addrAlonzoTxWitsL)
          & Ledger.witsTxL
          . Ledger.bootAddrTxWitsL
        %~ (<> wits ^. bootAddrAlonzoTxWitsL)

-- | Copies of the same transaction become one, at the position of the first, with the signatures and scripts of all of them.
mergeSubTxs :: [GYSubTx] -> [GYSubTx]
mergeSubTxs [] = []
mergeSubTxs (tx : others) = foldl' merge tx copies : mergeSubTxs different
 where
  (copies, different) = partition ((== subTxId tx) . subTxId) others

  merge (GYSubTx (Exp.SignedSubTx a)) (GYSubTx (Exp.SignedSubTx b)) =
    let wits = b ^. Ledger.witsTxL
     in GYSubTx $
          Exp.SignedSubTx $
            a
              & Ledger.witsTxL
              . Ledger.addrTxWitsL
              %~ (<> wits ^. Ledger.addrTxWitsL)
                & Ledger.witsTxL
                . Ledger.bootAddrTxWitsL
              %~ (<> wits ^. Ledger.bootAddrTxWitsL)
                & Ledger.witsTxL
                . Ledger.scriptTxWitsL
              %~ (<> wits ^. Ledger.scriptTxWitsL)

-- | The inner transaction without signatures.
unsignedSubTx :: GYSubTxBody -> GYSubTx
unsignedSubTx (GYSubTxBody (Exp.UnsignedSubTx tx)) = GYSubTx $ Exp.SignedSubTx tx

-------------------------------------------------------------------------------
-- Serialisation
-------------------------------------------------------------------------------

subTxBodyToCBOR :: GYSubTxBody -> BS.ByteString
subTxBodyToCBOR = Api.serialiseToCBOR . subTxBodyToApi

-- | Signatures are left out, if there are any.
subTxBodyFromCBOR :: BS.ByteString -> Either String GYSubTxBody
subTxBodyFromCBOR = bimap show withoutSignatures . Api.deserialiseFromCBOR Exp.AsUnsignedSubTx
 where
  withoutSignatures (Exp.UnsignedSubTx tx) =
    GYSubTxBody $
      Exp.UnsignedSubTx $
        tx
          & Ledger.witsTxL
          . Ledger.addrTxWitsL
          .~ mempty
            & Ledger.witsTxL
            . Ledger.bootAddrTxWitsL
          .~ mempty

subTxBodyToHex :: GYSubTxBody -> String
subTxBodyToHex = BS8.unpack . BS16.encode . subTxBodyToCBOR

subTxBodyFromHex :: String -> Either String GYSubTxBody
subTxBodyFromHex hex = BS16.decode (BS8.pack hex) >>= subTxBodyFromCBOR

subTxToCBOR :: GYSubTx -> BS.ByteString
subTxToCBOR = Api.serialiseToCBOR . subTxToApi

subTxFromCBOR :: BS.ByteString -> Either String GYSubTx
subTxFromCBOR = bimap show GYSubTx . Api.deserialiseFromCBOR Exp.AsSignedSubTx

subTxToHex :: GYSubTx -> String
subTxToHex = BS8.unpack . BS16.encode . subTxToCBOR

subTxFromHex :: String -> Either String GYSubTx
subTxFromHex hex = BS16.decode (BS8.pack hex) >>= subTxFromCBOR

-------------------------------------------------------------------------------
-- Content
-------------------------------------------------------------------------------

viewSubTx :: GYSubTx -> Exp.TxView Ledger.SubTx (LedgerEra Exp.DijkstraEra)
viewSubTx = Exp.viewSignedSubTx . subTxToApi

-- | Signatures do not change it.
subTxId :: GYSubTx -> GYTxId
subTxId = txIdFromApi . Exp.tvId . viewSubTx

-- | The UTxOs that the inner transaction spends.
subTxTxIns :: GYSubTx -> [GYTxOutRef]
subTxTxIns = map txOutRefFromApi . Exp.bvIns . Exp.tvBody . viewSubTx

subTxTxInsReference :: GYSubTx -> [GYTxOutRef]
subTxTxInsReference = map txOutRefFromApi . Exp.bvInsReference . Exp.tvBody . viewSubTx

-- | The UTxOs that the inner transaction creates.
subTxUTxOs :: GYSubTx -> GYUTxOs
subTxUTxOs = utxosFromList . map fst . subTxUTxOsWithDatums

subTxUTxOsWithDatums :: GYSubTx -> [(GYUTxO, Maybe GYDatum)]
subTxUTxOsWithDatums = txViewUTxOsWithDatums Exp.DijkstraEra . viewSubTx

subTxMintValue :: GYSubTx -> GYValue
subTxMintValue = valueFromApi . foldMap (uncurry Api.policyAssetsToValue) . Map.toList . Exp.bvMintValue . Exp.tvBody . viewSubTx

subTxValidityRange :: GYSubTx -> (Maybe GYSlot, Maybe GYSlot)
subTxValidityRange tx =
  let body = Exp.tvBody $ viewSubTx tx
   in (slotFromApi <$> Exp.bvValidityLowerBound body, slotFromApi <$> Exp.bvValidityUpperBound body)

-- | The guards that the transaction which carries this one must have.
subTxTopLevelGuards :: GYSubTx -> [GYTopLevelGuard]
subTxTopLevelGuards = map topLevelGuardFromLedger . Map.toList . Exp.bvRequiredTopLevelGuards . Exp.tvBody . viewSubTx

-------------------------------------------------------------------------------
-- Guards
-------------------------------------------------------------------------------

-- | A guard that the outermost transaction must have. Only a Plutus script gets a datum.
data GYTopLevelGuard
  = GYTopLevelGuardKey !GYPubKeyHash
  | GYTopLevelGuardSimpleScript !GYScriptHash
  | GYTopLevelGuardPlutusScript !GYScriptHash !GYDatum
  deriving stock (Eq, Show)

topLevelGuardToLedger :: Ledger.AlonzoEraScript era => GYTopLevelGuard -> (Ledger.Credential Ledger.Guard, Ledger.StrictMaybe (Ledger.Data era))
topLevelGuardToLedger = \case
  GYTopLevelGuardKey pkh -> (Ledger.KeyHashObj $ pubKeyHashToLedger pkh, Ledger.SNothing)
  GYTopLevelGuardSimpleScript sh -> (Ledger.ScriptHashObj $ scriptHashToLedger sh, Ledger.SNothing)
  GYTopLevelGuardPlutusScript sh datum -> (Ledger.ScriptHashObj $ scriptHashToLedger sh, Ledger.SJust $ Api.toAlonzoData $ datumToApi' datum)

topLevelGuardFromLedger :: (Ledger.Credential Ledger.Guard, Ledger.StrictMaybe (Ledger.Data era)) -> GYTopLevelGuard
topLevelGuardFromLedger = \case
  (Ledger.KeyHashObj kh, _) -> GYTopLevelGuardKey $ pubKeyHashFromLedger $ Ledger.coerceKeyRole kh
  (Ledger.ScriptHashObj sh, Ledger.SNothing) -> GYTopLevelGuardSimpleScript $ scriptHashFromLedger sh
  (Ledger.ScriptHashObj sh, Ledger.SJust datum) -> GYTopLevelGuardPlutusScript (scriptHashFromLedger sh) $ datumFromApi' $ Api.fromAlonzoData datum

-------------------------------------------------------------------------------
-- Transactions that carry others
-------------------------------------------------------------------------------

-- | The inner transactions that a transaction carries, in the order in which the ledger applies them.
txBodySubTxs :: GYTxBody -> [GYSubTx]
txBodySubTxs body = case unsignedTx body of
  GYTx Exp.ConwayEra _ -> []
  GYTx Exp.DijkstraEra (Api.ShelleyTx _ tx) -> map (GYSubTx . Exp.SignedSubTx) $ toList $ tx ^. Ledger.bodyTxL . Ledger.subTransactionsTxBodyL

-- | Like 'txBodyTxIns', including what the inner transactions spend.
txBodyAllTxIns :: GYTxBody -> [GYTxOutRef]
txBodyAllTxIns body = txBodyTxIns body <> concatMap subTxTxIns (txBodySubTxs body)

-- | Like 'txBodyUTxOs', including what the inner transactions create.
txBodyAllUTxOs :: GYTxBody -> GYUTxOs
txBodyAllUTxOs = utxosFromList . map fst . txBodyAllUTxOsWithDatums

-- | Like 'txBodyUTxOsWithDatums', including what the inner transactions create.
txBodyAllUTxOsWithDatums :: GYTxBody -> [(GYUTxO, Maybe GYDatum)]
txBodyAllUTxOsWithDatums body = txBodyUTxOsWithDatums body <> concatMap subTxUTxOsWithDatums (txBodySubTxs body)
