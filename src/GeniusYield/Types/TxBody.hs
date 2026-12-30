{- |
Module      : GeniusYield.Types.TxBody
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Types.TxBody (
  -- * Transaction body
  GYTxBody (..),
  txBodyEra,

  -- * Conversions
  txBodyFromApi,
  txBodyToApi,

  -- * Transaction creation
  signGYTxBody,
  signGYTxBody',
  signTx,
  unsignedTx,
  makeSignedTransaction,
  makeSignedTransaction',
  appendWitnessGYTx,
  signGYTx,
  signGYTx',

  -- * Functions
  txBodyFromHex,
  txBodyFromHexBS,
  txBodyFromCBOR,
  txBodyToHex,
  txBodyToHexBS,
  txBodyFee,
  txBodyFeeValue,
  txBodyUTxOs,
  txBodyUTxOsWithDatums,
  txViewUTxOsWithDatums,
  txBodyTxIns,
  txBodyTxInsReference,
  txBodyTxId,
  txBodyToApiTxBodyContent,
  txBodyReqSignatories,
  txBodyMintValue,
  txBodyValidityRange,
  txBodyCollateral,
  txBodyCollateralReturnOutput,
  txBodyCollateralReturnOutputValue,
  txBodyTotalCollateralLovelace,
  getTxBody,
) where

import Cardano.Api qualified as Api
import Cardano.Api qualified as Api.S
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Ledger.Coin qualified as Ledger
import Cardano.Ledger.Core qualified as Ledger (TxLevel (..))
import Cardano.Ledger.Credential qualified as Ledger
import Cardano.Ledger.Keys qualified as Ledger
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as BS16
import Data.ByteString.Char8 qualified as BS8
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import GeniusYield.Imports
import GeniusYield.Types.Datum (GYDatum, datumFromApi', datumHashToApi)
import GeniusYield.Types.Era
import GeniusYield.Types.Key (GYSomeSigningKey (GYSomeSigningKey))
import GeniusYield.Types.Key.Class (
  ToShelleyWitnessSigningKey,
  toShelleyWitnessSigningKey,
 )
import GeniusYield.Types.PubKeyHash (GYPubKeyHash, pubKeyHashFromApi)
import GeniusYield.Types.Slot
import GeniusYield.Types.Tx
import GeniusYield.Types.TxOutRef
import GeniusYield.Types.UTxO
import GeniusYield.Types.Value

-- | Transaction body: the part which is then signed. It has the format of the Conway or the Dijkstra era.
data GYTxBody = forall era. Exp.IsEra era => GYTxBody !(Exp.Era era) !(Api.TxBody era)

instance Show GYTxBody where
  showsPrec d (GYTxBody _ body) = showsPrec d body

instance Eq GYTxBody where
  GYTxBody Exp.ConwayEra body1 == GYTxBody Exp.ConwayEra body2 = body1 == body2
  GYTxBody Exp.DijkstraEra body1 == GYTxBody Exp.DijkstraEra body2 = body1 == body2
  _ == _ = False

-- | The era whose format the transaction has.
txBodyEra :: GYTxBody -> GYEra
txBodyEra (GYTxBody era _) = eraFromExp era

txBodyFromApi :: Exp.IsEra era => Api.TxBody era -> GYTxBody
txBodyFromApi = GYTxBody Exp.useEra

txBodyToApi :: GYTxBody -> Api.InAnyShelleyBasedEra Api.TxBody
txBodyToApi (GYTxBody era body) = Exp.obtainCommonConstraints era $ Api.InAnyShelleyBasedEra (Api.convert era) body

-- | Sign a transaction body with (potentially) multiple keys.
signGYTxBody :: ToShelleyWitnessSigningKey a => GYTxBody -> [a] -> GYTx
signGYTxBody = signTx

{-# DEPRECATED signTx "Use signGYTxBody." #-}
signTx :: ToShelleyWitnessSigningKey a => GYTxBody -> [a] -> GYTx
signTx txBody skeys = signWith txBody $ map toShelleyWitnessSigningKey skeys

signWith :: GYTxBody -> [Api.ShelleyWitnessSigningKey] -> GYTx
signWith (GYTxBody era txBody) = GYTx era . Api.signShelleyTransaction (Api.convert era) txBody

-- | Sign a transaction body with (potentially) multiple keys of potentially different nature.
signGYTxBody' :: GYTxBody -> [GYSomeSigningKey] -> GYTx
signGYTxBody' txBody skeys = signWith txBody $ map (\(GYSomeSigningKey a) -> toShelleyWitnessSigningKey a) skeys

-- | Make a signed transaction given the transaction body & list of key witnesses, represented in `GYTxWitness`.
makeSignedTransaction :: GYTxWitness -> GYTxBody -> GYTx
makeSignedTransaction txWit (GYTxBody era txBody) = Exp.obtainCommonConstraints era $ makeSignedTransaction' (txWitToKeyWitnessApi txWit) txBody

-- | Make a signed transaction given the transaction body & list of key witnesses.
makeSignedTransaction' :: Exp.IsEra era => [Api.S.KeyWitness era] -> Api.TxBody era -> GYTx
makeSignedTransaction' = fmap txFromApi <$> Api.makeSignedTransaction

-- | Add a key witness(s) to a transaction, represented in `GYTxWitness`, which might already have previous key witnesses.
appendWitnessGYTx :: GYTxWitness -> GYTx -> GYTx
appendWitnessGYTx txWit (GYTx era previousTx) =
  let (txBody, previousKeyWitnessesList) = Api.S.getTxBodyAndWitnesses previousTx
   in Exp.obtainCommonConstraints era $ makeSignedTransaction' (previousKeyWitnessesList ++ txWitToKeyWitnessApi txWit) txBody

-- | Sign a transaction with (potentially) multiple keys and add your witness(s) among previous key witnesses, if any.
signGYTx :: ToShelleyWitnessSigningKey a => GYTx -> [a] -> GYTx
signGYTx previousTx skeys = signGYTx'' previousTx $ map toShelleyWitnessSigningKey skeys

-- | Sign a transaction with (potentially) multiple keys and add your witness(s) among previous key witnesses, if any.
signGYTx'' :: GYTx -> [Api.ShelleyWitnessSigningKey] -> GYTx
signGYTx'' (GYTx era previousTx) skeys =
  let (txBody, previousKeyWitnessesList) = Api.S.getTxBodyAndWitnesses previousTx
      appendKeyWitnessList = map (Api.makeShelleyKeyWitness (Api.convert era) txBody) skeys
   in makeSignedTransaction' (previousKeyWitnessesList ++ appendKeyWitnessList) txBody

-- | Sign a transaction with (potentially) multiple keys of potentially different nature and add your witness(s) among previous key witnesses, if any.
signGYTx' :: GYTx -> [GYSomeSigningKey] -> GYTx
signGYTx' previousTx skeys = signGYTx'' previousTx (map (\(GYSomeSigningKey a) -> toShelleyWitnessSigningKey a) skeys)

-- | Create an unsigned transaction from the body.
unsignedTx :: GYTxBody -> GYTx
unsignedTx (GYTxBody era body) = GYTx era (Api.Tx body [])

-- | Get `GYTxBody` from it's /hex/ CBOR encoding given as `String`. Note that the given serialized input is not of form @transaction_body@ as defined in [CDDL](https://github.com/input-output-hk/cardano-ledger/blob/master/eras/babbage/test-suite/cddl-files/babbage.cddl) but rather it's the serialisation of Cardano API library's `TxBody` type.
txBodyFromHex :: String -> Maybe GYTxBody
txBodyFromHex = rightToMaybe . txBodyFromHexBS . BS8.pack

-- | Get `GYTxBody` from it's /hex/ CBOR encoding given as `ByteString`. Note that the given serialized input is not of form @transaction_body@ as defined in [CDDL](https://github.com/input-output-hk/cardano-ledger/blob/master/eras/babbage/test-suite/cddl-files/babbage.cddl) but rather it's the serialisation of Cardano API library's `TxBody` type.
txBodyFromHexBS :: BS.ByteString -> Either String GYTxBody
txBodyFromHexBS bs = BS16.decode bs >>= txBodyFromCBOR

-- | Get `GYTxBody` from it's CBOR encoding. Note that the given serialized input is not of form @transaction_body@ as defined in [CDDL](https://github.com/input-output-hk/cardano-ledger/blob/master/eras/babbage/test-suite/cddl-files/babbage.cddl) but rather it's the serialisation of Cardano API library's `TxBody` type.
txBodyFromCBOR :: BS.ByteString -> Either String GYTxBody
txBodyFromCBOR = fmap getTxBody . txFromCBOR

-- | Serialise `GYTxBody` to get hex encoded CBOR string represented as `String`. Obtained result does not correspond to @transaction_body@ as defined in [CDDL](https://github.com/input-output-hk/cardano-ledger/blob/master/eras/babbage/test-suite/cddl-files/babbage.cddl) but rather it's the serialisation of Cardano API library's `TxBody` type.
txBodyToHex :: GYTxBody -> String
txBodyToHex = BS8.unpack . txBodyToHexBS

-- | Serialise `GYTxBody` to get hex encoded CBOR string represented as `ByteString`. Obtained result does not correspond to @transaction_body@ as defined in [CDDL](https://github.com/input-output-hk/cardano-ledger/blob/master/eras/babbage/test-suite/cddl-files/babbage.cddl) but rather it's the serialisation of Cardano API library's `TxBody` type.
txBodyToHexBS :: GYTxBody -> BS.ByteString
txBodyToHexBS = BS16.encode . txBodyToCBOR

-- | Serialise `GYTxBody` to get CBOR bytestring. Obtained result does not correspond to @transaction_body@ as defined in [CDDL](https://github.com/input-output-hk/cardano-ledger/blob/master/eras/babbage/test-suite/cddl-files/babbage.cddl) but rather it's the serialisation of Cardano API library's `TxBody` type.
txBodyToCBOR :: GYTxBody -> BS.ByteString
txBodyToCBOR = txToCBOR . unsignedTx

txBodyToApiTxBodyContent :: GYTxBody -> Api.InAnyShelleyBasedEra (Api.TxBodyContent Api.ViewTx)
txBodyToApiTxBodyContent (GYTxBody era body) = Exp.obtainCommonConstraints era $ Api.InAnyShelleyBasedEra (Api.convert era) $ Api.getTxBodyContent body

-- | Runs the continuation with what the transaction contains.
withTxView :: GYTxBody -> (forall era. Exp.IsEra era => Exp.Era era -> Exp.TxView Ledger.TopTx (LedgerEra era) -> r) -> r
withTxView body k = case unsignedTx body of
  GYTx era (Api.ShelleyTx _ tx) -> k era $ Exp.obtainCommonConstraints era $ Exp.viewUnsignedTx era $ Exp.UnsignedTx tx

-- | Return the fees in lovelace.
txBodyFee :: GYTxBody -> Integer
txBodyFee body = withTxView body $ \_ tx -> Ledger.unCoin $ Exp.ttvFee $ Exp.bvTopTxOnlyFields $ Exp.tvBody tx

-- | Return the fees as 'GYValue'.
txBodyFeeValue :: GYTxBody -> GYValue
txBodyFeeValue = valueFromLovelace . txBodyFee

-- | Return utxos created by tx (body), without those of the transactions it carries. See 'GeniusYield.Types.SubTx.txBodyAllUTxOs'.
txBodyUTxOs :: GYTxBody -> GYUTxOs
txBodyUTxOs = utxosFromList . fmap fst . txBodyUTxOsWithDatums

txBodyUTxOsWithDatums :: GYTxBody -> [(GYUTxO, Maybe GYDatum)]
txBodyUTxOsWithDatums body = withTxView body txViewUTxOsWithDatums

-- | The outputs of a transaction, which may be an inner one.
txViewUTxOsWithDatums :: Exp.Era era -> Exp.TxView level (LedgerEra era) -> [(GYUTxO, Maybe GYDatum)]
txViewUTxOsWithDatums era tx =
  let datums = Exp.twvDatums $ Exp.tvWitnesses tx
      withDatum utxo =
        ( utxo
        , case utxoOutDatum utxo of
            GYOutDatumNone -> Nothing
            GYOutDatumInline d -> Just d
            GYOutDatumHash h -> let Api.ScriptDataHash h' = datumHashToApi h in datumFromApi' . Api.fromAlonzoData <$> Map.lookup h' datums
        )
   in Exp.obtainCommonConstraints era $
        zipWith
          (\i out -> withDatum $ outputToUTxO era (Api.TxIn (Exp.tvId tx) (wordToApiIx i)) out)
          [0 ..]
          (Exp.bvOuts $ Exp.tvBody tx)

outputToUTxO :: Exp.Era era -> Api.TxIn -> Exp.TxOut (LedgerEra era) -> GYUTxO
outputToUTxO era ref (Exp.TxOut out) = Exp.obtainCommonConstraints era $ utxoFromApi' ref $ Api.fromShelleyTxOut (Api.convert era) out

-- | Returns the 'GYTxOutRef' consumed by the tx, without those of the transactions it carries. See 'GeniusYield.Types.SubTx.txBodyAllTxIns'.
txBodyTxIns :: GYTxBody -> [GYTxOutRef]
txBodyTxIns body = withTxView body $ \_ -> map txOutRefFromApi . Exp.bvIns . Exp.tvBody

-- | Returns the 'GYTxOutRef' for the reference inputs present in the tx.
txBodyTxInsReference :: GYTxBody -> [GYTxOutRef]
txBodyTxInsReference body = withTxView body $ \_ -> map txOutRefFromApi . Exp.bvInsReference . Exp.tvBody

-- | Returns the 'GYTxId' of the given 'GYTxBody'.
txBodyTxId :: GYTxBody -> GYTxId
txBodyTxId (GYTxBody _ body) = txIdFromApi $ Api.getTxId body

-- | Returns the 'GYTxBody' of the given 'GYTx'.
getTxBody :: GYTx -> GYTxBody
getTxBody (GYTx era tx) = GYTxBody era $ Api.getTxBody tx

-- | Returns the required signatories of the given 'GYTxBody'. In the Dijkstra era, these are its key guards.
txBodyReqSignatories :: GYTxBody -> Set.Set GYPubKeyHash
txBodyReqSignatories body = withTxView body $ \_ tx ->
  let Exp.TxExtraKeyWitnesses signers = Exp.ttvExtraKeyWits $ Exp.bvTopTxOnlyFields $ Exp.tvBody tx
      guards = [Api.PaymentKeyHash $ Ledger.coerceKeyRole kh | Ledger.KeyHashObj kh <- Exp.bvGuards $ Exp.tvBody tx]
   in Set.fromList $ pubKeyHashFromApi <$> signers <> guards

-- | Returns the mint 'GYValue' of the given 'GYTxBody'.
txBodyMintValue :: GYTxBody -> GYValue
txBodyMintValue body = withTxView body $ \_ -> valueFromApi . foldMap (uncurry Api.policyAssetsToValue) . Map.toList . Exp.bvMintValue . Exp.tvBody

-- | Returns the validity range of the given 'GYTxBody'.
txBodyValidityRange :: GYTxBody -> (Maybe GYSlot, Maybe GYSlot)
txBodyValidityRange body = withTxView body $ \_ (Exp.tvBody -> tx) -> (slotFromApi <$> Exp.bvValidityLowerBound tx, slotFromApi <$> Exp.bvValidityUpperBound tx)

-- | Returns the set of 'GYTxOutRef' used as collateral in the given 'GYTxBody'.
txBodyCollateral :: GYTxBody -> Set GYTxOutRef
txBodyCollateral body = withTxView body $ \_ -> Set.fromList . map txOutRefFromApi . Exp.ttvInsCollateral . Exp.bvTopTxOnlyFields . Exp.tvBody

-- | Returns the total collateral for the given transaction body.
txBodyTotalCollateralLovelace :: GYTxBody -> Natural
txBodyTotalCollateralLovelace body = withTxView body $ \_ tx ->
  case Exp.ttvTotalCollateral $ Exp.bvTopTxOnlyFields $ Exp.tvBody tx of
    Nothing -> 0
    Just (Exp.TxTotalCollateral (Ledger.Coin l))
      | l >= 0 -> fromInteger l
      | otherwise -> error $ "negative total collateral: " <> show l

-- | The output that returns the rest of the collateral. Its reference is not meaningful.
collateralReturnUTxO :: GYTxBody -> Maybe GYUTxO
collateralReturnUTxO body = withTxView body $ \era tx ->
  outputToUTxO era (Api.TxIn (Exp.tvId tx) (wordToApiIx 0)) <$> Exp.ttvReturnCollateral (Exp.bvTopTxOnlyFields $ Exp.tvBody tx)

txBodyCollateralReturnOutput :: GYTxBody -> Api.TxReturnCollateral Api.CtxTx ApiEra
txBodyCollateralReturnOutput = maybe Api.TxReturnCollateralNone (Api.TxReturnCollateral Api.BabbageEraOnwardsConway . utxoToApi) . collateralReturnUTxO

txBodyCollateralReturnOutputValue :: GYTxBody -> GYValue
txBodyCollateralReturnOutputValue = maybe mempty utxoValue . collateralReturnUTxO
