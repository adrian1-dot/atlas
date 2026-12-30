module GeniusYield.Providers.Blockfrost (
  BlockfrostProviderException (..),
  Blockfrost.Project,
  blockfrostProtocolParams,
  protocolParamsFromBlockfrost,
  blockfrostStakePools,
  blockfrostSystemStart,
  blockfrostEraHistory,
  blockfrostQueryUtxo,
  blockfrostLookupDatum,
  blockfrostGetSlotOfCurrentBlock,
  blockfrostSubmitTx,
  blockfrostAwaitTxConfirmed,
  blockfrostStakeAddressInfo,
  blockfrostGovState,
  blockfrostDRepState,
  blockfrostDRepsState,
  blockfrostConstitution,
  blockfrostProposals,
  blockfrostMempoolTxs,
  networkIdToProjectCustom,
) where

import Blockfrost.Client (unQuantity)
import Blockfrost.Client qualified as Blockfrost
import Cardano.Api qualified as Api
import Cardano.Api qualified as Api.S
import Cardano.Api.Ledger qualified as Api.L
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger (BoundedRational, Milliseconds32 (..), nonZero)
import Cardano.Ledger.Conway.PParams (
  ConwayPParams (..),
  THKD (..),
 )
import Cardano.Ledger.Core qualified as Ledger (eraProtVerLow, upgradePParams)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.PParams (UpgradeDijkstraPParams (..))
import Cardano.Ledger.Plutus qualified as Ledger
import Cardano.Slotting.Slot qualified as CSlot
import Cardano.Slotting.Time qualified as CTime
import Control.Concurrent (threadDelay)
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad ((<=<))
import Control.Monad.Except (throwError)
import Data.Aeson qualified as Aeson
import Data.ByteString.Base16 qualified as BS16
import Data.ByteString.Lazy qualified as LBS
import Data.Either.Combinators (maybeToRight)
import Data.Foldable (fold)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time.Clock.POSIX qualified as Time
import GeniusYield.Imports
import GeniusYield.Providers.Common
import GeniusYield.Types
import GeniusYield.Utils (serialiseToBech32WithPrefix)
import Money qualified
import Ouroboros.Consensus.HardFork.History (EraParams (eraGenesisWin))
import Ouroboros.Consensus.HardFork.History qualified as Ouroboros
import PlutusTx.Builtins qualified as Plutus
import Servant.Client (parseBaseUrl)
import Web.HttpApiData qualified as Web

data BlockfrostProviderException
  = BlpvApiError !Text !Blockfrost.BlockfrostError
  | -- | This error should never actually happen (unless there's a bug).
    BlpvDeserializeFailure !Text !SomeDeserializeError
  | BlpvNoSlotInfo !Blockfrost.BlockHash
  | BlpvIncorrectEraHistoryLength ![Blockfrost.NetworkEraSummary]
  deriving stock (Eq, Show)
  deriving anyclass Exception

throwBlpvApiError :: Text -> Blockfrost.BlockfrostError -> IO a
throwBlpvApiError locationInfo =
  throwIO . BlpvApiError locationInfo . silenceHeadersBlockfrostClientError

handleBlockfrostError :: Text -> Either Blockfrost.BlockfrostError a -> IO a
handleBlockfrostError locationInfo = either (throwBlpvApiError locationInfo) pure

silenceHeadersBlockfrostClientError :: Blockfrost.BlockfrostError -> Blockfrost.BlockfrostError
silenceHeadersBlockfrostClientError (Blockfrost.ServantClientError e) = Blockfrost.ServantClientError . hideHostClientError $ silenceHeadersClientError e
silenceHeadersBlockfrostClientError other = other

lovelacesToInteger :: Blockfrost.Lovelaces -> Integer
lovelacesToInteger = fromIntegral

gyAddressToBlockfrost :: GYAddress -> Blockfrost.Address
gyAddressToBlockfrost = Blockfrost.mkAddress . addressToText

gyPaymentCredentialToBlockfrost :: GYPaymentCredential -> Blockfrost.Address
gyPaymentCredentialToBlockfrost cred = Blockfrost.mkAddress $ case cred of
  GYPaymentCredentialByKey _ -> paymentCredentialToBech32 cred
  GYPaymentCredentialByScript sh -> serialiseToBech32WithPrefix "addr_vkh" $ scriptHashToApi sh -- A bug in BF.

-- | Creates a 'GYValue' from a 'Blockfrost.Amount', may fail parsing blockfrost returned asset class.
amountToValue :: Blockfrost.Amount -> Either Text GYValue
amountToValue (Blockfrost.AdaAmount lovelaces) = pure . valueSingleton GYLovelace $ lovelacesToInteger lovelaces
amountToValue (Blockfrost.AssetAmount sdiscr) = do
  cs <- Web.parseUrlPiece csPart
  tkName <- Web.parseUrlPiece tkNamePart
  pure . valueSingleton (GYToken cs tkName) $ Money.someDiscreteAmount sdiscr
 where
  csAndTkname = Money.someDiscreteCurrency sdiscr
  -- Blockfrost uses no separator between CS and TkName.
  (csPart, tkNamePart) = Text.splitAt 56 csAndTkname

-------------------------------------------------------------------------------
-- Submit
-------------------------------------------------------------------------------

blockfrostSubmitTx :: Blockfrost.Project -> GYSubmitTx
blockfrostSubmitTx proj tx = do
  txId <-
    handleBlockfrostSubmitError
      <=< Blockfrost.runBlockfrost proj
        . Blockfrost.submitTx
        . Blockfrost.CBORString
        . LBS.fromStrict
        . txToCBOR
      $ tx
  either
    (throwIO . BlpvDeserializeFailure locationIdent . DeserializeErrorHex . Text.pack)
    pure
    . txIdFromHexE
    . Text.unpack
    $ Blockfrost.unTxHash txId
 where
  locationIdent = "SubmitTx"
  handleBlockfrostSubmitError = either (throwIO . SubmitTxException . Text.pack . show . silenceHeadersBlockfrostClientError) pure

-------------------------------------------------------------------------------
-- Await tx confirmation
-------------------------------------------------------------------------------

-- | Awaits for the confirmation of a given 'GYTxId'
blockfrostAwaitTxConfirmed :: Blockfrost.Project -> GYAwaitTx
blockfrostAwaitTxConfirmed proj p@GYAwaitTxParameters {..} txId = blpAwaitTx 0
 where
  blpAwaitTx :: Int -> IO ()
  blpAwaitTx attempt | maxAttempts <= attempt = throwIO $ GYAwaitTxException p
  blpAwaitTx attempt = do
    eTxInfo <- blockfrostQueryTx proj txId
    case eTxInfo of
      Left (Blockfrost.BlockfrostNotFound _) ->
        threadDelay checkInterval
          >> blpAwaitTx (attempt + 1)
      Left err -> throwBlpvApiError "AwaitTx" err
      Right txInfo ->
        blpAwaitBlock attempt $
          Blockfrost._transactionBlock txInfo

  blpAwaitBlock :: Int -> Blockfrost.BlockHash -> IO ()
  blpAwaitBlock attempt _ | maxAttempts <= attempt = throwIO $ GYAwaitTxException p
  blpAwaitBlock attempt blockHash = do
    eBlockInfo <- blockfrostQueryBlock proj blockHash
    case eBlockInfo of
      Left (Blockfrost.BlockfrostNotFound _) ->
        threadDelay checkInterval
          >> blpAwaitBlock (attempt + 1) blockHash
      Left err -> throwBlpvApiError "AwaitBlock" err
      Right blockInfo
        | attempt + 1 == maxAttempts ->
            when (Blockfrost._blockConfirmations blockInfo < toInteger confirmations) $
              throwIO $
                GYAwaitTxException p
      Right blockInfo ->
        when (Blockfrost._blockConfirmations blockInfo < toInteger confirmations) $
          threadDelay checkInterval >> blpAwaitBlock (attempt + 1) blockHash

blockfrostQueryBlock ::
  Blockfrost.Project ->
  Blockfrost.BlockHash ->
  IO (Either Blockfrost.BlockfrostError Blockfrost.Block)
blockfrostQueryBlock proj =
  Blockfrost.runBlockfrost proj
    . Blockfrost.getBlock
    . Right

blockfrostQueryTx ::
  Blockfrost.Project ->
  GYTxId ->
  IO (Either Blockfrost.BlockfrostError Blockfrost.Transaction)
blockfrostQueryTx proj =
  Blockfrost.runBlockfrost proj
    . Blockfrost.getTx
    . Blockfrost.TxHash
    . Api.serialiseToRawBytesHexText
    . txIdToApi

-------------------------------------------------------------------------------
-- Slot actions
-------------------------------------------------------------------------------

blockfrostGetSlotOfCurrentBlock :: Blockfrost.Project -> IO GYSlot
blockfrostGetSlotOfCurrentBlock proj = do
  Blockfrost.Block {_blockSlot = slotMaybe, _blockHash = hash} <-
    Blockfrost.runBlockfrost proj Blockfrost.getLatestBlock >>= handleBlockfrostError "Slot"
  case slotMaybe of
    Nothing -> throwIO $ BlpvNoSlotInfo hash
    Just x -> pure . slotFromApi . Api.SlotNo . fromInteger $ Blockfrost.unSlot x

-------------------------------------------------------------------------------
-- Query UTxO
-------------------------------------------------------------------------------

blockfrostQueryUtxo :: Blockfrost.Project -> GYQueryUTxO
blockfrostQueryUtxo proj =
  GYQueryUTxO
    { gyQueryUtxosAtTxOutRefs' = blockfrostUtxosAtTxOutRefs proj
    , gyQueryUtxosAtTxOutRefsWithDatums' = Nothing -- Will use the default implementation.
    , gyQueryUtxoAtTxOutRef' = blockfrostUtxosAtTxOutRef proj
    , gyQueryUtxoRefsAtAddress' = gyQueryUtxoRefsAtAddressDefault $ blockfrostUtxosAtAddress proj
    , gyQueryUtxosAtAddresses' = gyQueryUtxoAtAddressesDefault $ blockfrostUtxosAtAddress proj
    , gyQueryUtxosAtAddress' = blockfrostUtxosAtAddress proj
    , gyQueryUtxosWithAsset' = blockfrostUtxosWithAsset proj
    , gyQueryUtxosAtAddressWithDatums' = Nothing
    , gyQueryUtxosAtAddressesWithDatums' = Nothing -- Will use the default implementation.
    , gyQueryUtxosAtPaymentCredential' = blockfrostUtxosAtPaymentCredential proj
    , gyQueryUtxosAtPaymentCredWithDatums' = Nothing -- Will use the default implementation.
    , gyQueryUtxosAtPaymentCredentials' = gyQueryUtxoAtPaymentCredentialsDefault $ blockfrostUtxosAtPaymentCredential proj
    , gyQueryUtxosAtPaymentCredsWithDatums' = Nothing -- Will use the default implementation.
    }

transformUtxo :: (Blockfrost.AddressUtxo, Maybe GYAnyScript) -> Either SomeDeserializeError GYUTxO
transformUtxo (Blockfrost.AddressUtxo {..}, ms) = do
  val <- bimap DeserializeErrorAssetClass fold $ traverse amountToValue _addressUtxoAmount
  addr <- maybeToRight DeserializeErrorAddress $ addressFromTextMaybe $ Blockfrost.unAddress _addressUtxoAddress
  ref <-
    first DeserializeErrorHex . Web.parseUrlPiece $
      Blockfrost.unTxHash _addressUtxoTxHash <> Text.pack ('#' : show _addressUtxoOutputIndex)
  d <- outDatumFromBlockfrost _addressUtxoDataHash _addressUtxoInlineDatum
  pure
    GYUTxO
      { utxoRef = ref
      , utxoAddress = addr
      , utxoValue = val
      , utxoOutDatum = d
      , utxoRefScript = ms
      }

blockfrostUtxosAtAddress :: Blockfrost.Project -> GYAddress -> Maybe GYAssetClass -> IO GYUTxOs
blockfrostUtxosAtAddress proj addr mAssetClass = do
  let extractedAssetClass = extractAssetClass mAssetClass
  {- 'Blockfrost.getAddressUtxos' doesn't return all utxos at that address, only the first 100 or so.
  Have to handle paging manually for all. -}
  addrUtxos <- handler
    <=< Blockfrost.runBlockfrost proj
      . Blockfrost.allPages
    $ \paged ->
      case extractedAssetClass of
        Nothing -> Blockfrost.getAddressUtxos' (gyAddressToBlockfrost addr) paged Blockfrost.Ascending
        Just (ac, tn) -> Blockfrost.getAddressUtxosAsset' (gyAddressToBlockfrost addr) (Blockfrost.mkAssetId $ ac <> tn) paged Blockfrost.Ascending
  addrUtxos' <- mapM (\x -> lookupScriptHashIO proj (Blockfrost._addressUtxoReferenceScriptHash x) >>= \mrs -> return (x, mrs)) addrUtxos
  case traverse transformUtxo addrUtxos' of
    Left err -> throwIO $ BlpvDeserializeFailure locationIdent err
    Right x -> pure $ utxosFromList x
 where
  locationIdent = "AddressUtxos"
  -- This particular error is fine in this case, we can just return empty list.
  handler (Left (Blockfrost.BlockfrostNotFound _)) = pure []
  handler other = handleBlockfrostError locationIdent other

blockfrostUtxosWithAsset :: Blockfrost.Project -> GYNonAdaToken -> IO GYUTxOs
blockfrostUtxosWithAsset proj ac = do
  let assetId = extractNonAdaToken ac & (\(pid, tn) -> Blockfrost.mkAssetId $ pid <> tn)
  assetAddrs <- handler
    <=< Blockfrost.runBlockfrost proj
      . Blockfrost.allPages
    $ \paged -> Blockfrost.getAssetAddresses' assetId paged Blockfrost.Ascending
  case traverse (addressFromBlockfrost . Blockfrost._assetAddressAddress) assetAddrs of
    Left err -> throwIO $ BlpvDeserializeFailure locationIdent err
    Right addrs -> do
      utxos <- traverse (\addr -> blockfrostUtxosAtAddress proj addr (Just (nonAdaTokenToAssetClass ac))) addrs
      pure $ mconcat utxos
 where
  locationIdent = "UtxosWithAsset"
  addressFromBlockfrost addr = maybeToRight DeserializeErrorAddress $ addressFromTextMaybe $ Blockfrost.unAddress addr
  -- This particular error is fine in this case, we can just return empty list.
  handler (Left (Blockfrost.BlockfrostNotFound _)) = pure []
  handler other = handleBlockfrostError locationIdent other

blockfrostUtxosAtPaymentCredential :: Blockfrost.Project -> GYPaymentCredential -> Maybe GYAssetClass -> IO GYUTxOs
blockfrostUtxosAtPaymentCredential proj cred mAssetClass = do
  let extractedAssetClass = extractAssetClass mAssetClass
  {- 'Blockfrost.getAddressUtxos' doesn't return all utxos at that address, only the first 100 or so.
  Have to handle paging manually for all. -}
  credUtxos <- handler
    <=< Blockfrost.runBlockfrost proj
      . Blockfrost.allPages
    $ \paged ->
      case extractedAssetClass of
        Nothing -> Blockfrost.getAddressUtxos' (gyPaymentCredentialToBlockfrost cred) paged Blockfrost.Ascending
        Just (ac, tn) -> Blockfrost.getAddressUtxosAsset' (gyPaymentCredentialToBlockfrost cred) (Blockfrost.mkAssetId $ ac <> tn) paged Blockfrost.Ascending
  credUtxos' <- mapM (\x -> lookupScriptHashIO proj (Blockfrost._addressUtxoReferenceScriptHash x) >>= \mrs -> return (x, mrs)) credUtxos
  case traverse transformUtxo credUtxos' of
    Left err -> throwIO $ BlpvDeserializeFailure locationIdent err
    Right x -> pure $ utxosFromList x
 where
  locationIdent = "PaymentCredentialUtxos"
  -- This particular error is fine in this case, we can just return empty list.
  handler (Left (Blockfrost.BlockfrostNotFound _)) = pure []
  handler other = handleBlockfrostError locationIdent other

blockfrostUtxosAtTxOutRef :: Blockfrost.Project -> GYTxOutRef -> IO (Maybe GYUTxO)
blockfrostUtxosAtTxOutRef proj ref = do
  let (Api.serialiseToRawBytesHexText -> txId, utxoIdx) = first txIdToApi $ txOutRefToTuple ref
  -- Get all UTxO outputs created by the tx id within the given tx out ref.
  txOutMaybe <-
    handler
      <=< Blockfrost.runBlockfrost proj . Blockfrost.getTxUtxos
      $ Blockfrost.TxHash txId
  -- Get the specific UTxO for the given index.
  let res =
        txOutMaybe
          >>= find
            (\(Blockfrost._utxoOutputOutputIndex -> idx) -> idx == toInteger utxoIdx)
            . Blockfrost._transactionUtxosOutputs
  case res of
    Nothing -> pure Nothing
    Just Blockfrost.UtxoOutput {..} -> do
      val <-
        either
          (throwIO . BlpvDeserializeFailure locationIdent . DeserializeErrorAssetClass)
          (pure . fold)
          $ traverse amountToValue _utxoOutputAmount
      addr <-
        maybe
          (throwIO $ BlpvDeserializeFailure locationIdent DeserializeErrorAddress)
          pure
          . addressFromTextMaybe
          $ Blockfrost.unAddress _utxoOutputAddress
      d <-
        either
          (throwIO . BlpvDeserializeFailure locationIdent)
          return
          $ outDatumFromBlockfrost _utxoOutputDataHash _utxoOutputInlineDatum
      ms <- lookupScriptHashIO proj _utxoOutputReferenceScriptHash
      pure $
        Just
          GYUTxO
            { utxoRef = ref
            , utxoAddress = addr
            , utxoValue = val
            , utxoOutDatum = d
            , utxoRefScript = ms
            }
 where
  -- This particular error is fine in this case, we can just return 'Nothing'.
  handler (Left (Blockfrost.BlockfrostNotFound _)) = pure Nothing
  handler other = handleBlockfrostError locationIdent $ Just <$> other
  locationIdent = "TxUtxos(single)"

blockfrostUtxosAtTxOutRefs :: Blockfrost.Project -> [GYTxOutRef] -> IO GYUTxOs
blockfrostUtxosAtTxOutRefs proj refs = do
  {- This combines utxo refs with the same tx id, yielding a 'Map Api.TxId (Set Integer)'.

  That is, a map from transaction hash to a set of utxo indices within that transaction,
  that the caller is interested in.
  -}
  let refMap =
        Map.fromListWith (<>) $
          map ((\(!txId, !utxoIdx) -> (txIdToApi txId, Set.singleton $ toInteger utxoIdx)) . txOutRefToTuple) refs
  {- For each tx id, query blockfrost for the utxo outputs produced by said tx.

  Once all the outputs are obtained, filter to only end up with the utxo indices the caller
  is interested in.
  -}
  txUtxoMap <- handleBlockfrostError locationIndent <=< Blockfrost.runBlockfrost proj . flip Map.traverseWithKey refMap $
    \txId idxs -> do
      res <-
        Blockfrost.tryError $
          Blockfrost.getTxUtxos . Blockfrost.TxHash $
            Api.serialiseToRawBytesHexText txId
      case res of
        Left (Blockfrost.BlockfrostNotFound _) -> pure []
        Left err -> throwError err
        Right (Blockfrost._transactionUtxosOutputs -> outs) ->
          pure $
            filter (\(Blockfrost._utxoOutputOutputIndex -> idx) -> idx `Set.member` idxs) outs
  -- Create a 'GYUTxOs' map from the 'Map Api.TxId [Blockfrost.UtxoOutput]', covering for deserialize failures.
  txUtxoMap' <- foldM f Map.empty $ Map.toList txUtxoMap
  case Map.traverseWithKey (traverse . transformUtxoOutput) txUtxoMap' of
    Left err -> throwIO $ BlpvDeserializeFailure locationIndent err
    Right res -> pure . utxosFromList . concat $ Map.elems res
 where
  locationIndent = "TxUtxos"

  f ::
    Map Api.S.TxId [(Blockfrost.UtxoOutput, Maybe GYAnyScript)] ->
    (Api.S.TxId, [Blockfrost.UtxoOutput]) ->
    IO (Map Api.S.TxId [(Blockfrost.UtxoOutput, Maybe GYAnyScript)])
  f m (tid, os) = do
    xs <- forM os $ \o -> lookupScriptHashIO proj (Blockfrost._utxoOutputReferenceScriptHash o) >>= \ms -> return (o, ms)
    return $ Map.insert tid xs m

-- | Helper to transform a 'Blockfrost.UtxoOutput' into a 'GYUTxO'.
transformUtxoOutput :: Api.S.TxId -> (Blockfrost.UtxoOutput, Maybe GYAnyScript) -> Either SomeDeserializeError GYUTxO
transformUtxoOutput txId (Blockfrost.UtxoOutput {..}, ms) = do
  val <- bimap DeserializeErrorAssetClass fold $ traverse amountToValue _utxoOutputAmount
  addr <- maybeToRight DeserializeErrorAddress . addressFromTextMaybe $ Blockfrost.unAddress _utxoOutputAddress
  d <- outDatumFromBlockfrost _utxoOutputDataHash _utxoOutputInlineDatum
  ix <- maybeToRight (DeserializeErrorImpossibleBranch "output index too large") $ integralToApiIx _utxoOutputOutputIndex
  pure
    GYUTxO
      { utxoRef = txOutRefFromApi $ Api.TxIn txId ix
      , utxoAddress = addr
      , utxoValue = val
      , utxoOutDatum = d
      , utxoRefScript = ms
      }

-------------------------------------------------------------------------------
-- Parameters
-------------------------------------------------------------------------------

blockfrostProtocolParams :: Blockfrost.Project -> IO ApiProtocolParameters
blockfrostProtocolParams proj =
  Blockfrost.runBlockfrost proj Blockfrost.getLatestEpochProtocolParams
    >>= handleBlockfrostError "ProtocolParams"
    >>= evaluate
      . \pp -> case protocolParamsFromBlockfrost pp of
        ConwayProtocolParameters pp' -> ConwayProtocolParameters $ force pp'
        DijkstraProtocolParameters pp' -> DijkstraProtocolParameters $ force pp'

{- | The Dijkstra parameters if the network is in that era and the service has all the parameters that are new in it. If one is missing,
these are the Conway parameters. They are enough for a transaction in the Conway format, as long as the network has not changed the price
steps for reference scripts: Conway parameters have fixed ones. A missing @max_pledge_leverage@ or @peras_bootstrap_round@ does not count,
because the service returns null for them if the network has none.
-}
protocolParamsFromBlockfrost :: Blockfrost.ProtocolParams -> ApiProtocolParameters
protocolParamsFromBlockfrost Blockfrost.ProtocolParams {..} =
  case newInDijkstra of
    Just new | version _protocolParamsProtocolMajorVer >= Ledger.eraProtVerLow @DijkstraEra -> DijkstraProtocolParameters $ Ledger.upgradePParams new conway
    _noDijkstra -> ConwayProtocolParameters conway
 where
  newInDijkstra = do
    udppMaxRefScriptSizePerBlock <- int <$> _protocolParamsMaxRefScriptSizePerBlock
    udppMaxRefScriptSizePerTx <- int <$> _protocolParamsMaxRefScriptSizePerTx
    udppRefScriptCostStride <- fromMaybe (invalidResponse "Blockfrost" "refScriptCostStride is 0") . Ledger.nonZero . int <$> _protocolParamsRefScriptCostStride
    udppRefScriptCostMultiplier <- rational "refScriptCostMultiplier" <$> _protocolParamsRefScriptCostMultiplier
    udppMinPoolMargin <- rational "minPoolMargin" <$> _protocolParamsMinPoolMargin
    udppPlutusV4CostModel <- snd . costModel Ledger.PlutusV4 . map fromInteger <$> Map.lookup Blockfrost.PlutusV4 costModels
    udppLeiosAnnouncementPeriodLength <- Ledger.Milliseconds32 . int <$> _protocolParamsLeiosAnnouncementPeriodLength
    udppLeiosVotePeriodLength <- Ledger.Milliseconds32 . int <$> _protocolParamsLeiosVotePeriodLength
    udppLeiosDiffusionPeriodLength <- Ledger.Milliseconds32 . int <$> _protocolParamsLeiosDiffusionPeriodLength
    udppLeiosCommitteeSize <- int <$> _protocolParamsLeiosCommitteeSize
    udppLeiosQuorumStakeThreshold <- rational "leiosQuorumStakeThreshold" <$> _protocolParamsLeiosQuorumStakeThreshold
    udppMaxEndorserBlockReferencesSize <- int <$> _protocolParamsLeiosMaxEbReferencesSize
    udppMaxEndorserBlockTxsSize <- int <$> _protocolParamsLeiosMaxEbTxsSize
    udppMaxEndorserBlockExUnits <- exUnits <$> _protocolParamsLeiosMaxEbExSteps <*> _protocolParamsLeiosMaxEbExMem
    udppMaxRefScriptSizePerEndorserBlock <- int <$> _protocolParamsLeiosMaxRefScriptSizePerEb
    udppPerasMinCandidateBlockAge <- CSlot.SlotInterval . int <$> _protocolParamsPerasMinCandidateBlockAge
    udppPerasHealingFactor <- rational "perasHealingFactor" <$> _protocolParamsPerasHealingFactor
    udppPerasCertBoost <- int <$> _protocolParamsPerasCertBoost
    udppPerasTargetCommitteeSize <- int <$> _protocolParamsPerasTargetCommitteeSize
    udppPerasQuorumThresholdSafetyMargin <- rational "perasQuorumThresholdSafetyMargin" <$> _protocolParamsPerasQuorumThresholdSafetyMargin
    udppRefInputsCostPerMultiAssetByte <- coinPerByte "refInputsCostPerMultiAssetByte" <$> _protocolParamsRefInputsCostPerMultiAssetByte
    udppRefInputsCostPerDatumByte <- coinPerByte "refInputsCostPerDatumByte" <$> _protocolParamsRefInputsCostPerDatumByte
    pure
      UpgradeDijkstraPParams
        { -- For these two, nothing is a value of its own.
          udppMaxPledgeLeverage = Ledger.MaxPledgeLeverage $ Ledger.maybeToStrictMaybe $ rational "maxPledgeLeverage" <$> _protocolParamsMaxPledgeLeverage
        , udppPerasBootstrapRound = Ledger.maybeToStrictMaybe $ int <$> _protocolParamsPerasBootstrapRound
        , ..
        }

  conway =
    Ledger.PParams $
      ConwayPParams
        { cppTxFeePerByte = THKD $ Api.L.CoinPerByte $ coin "cppTxFeePerByte" _protocolParamsMinFeeA
        , cppTxFeeFixed = THKD $ coin "cppTxFeeFixed" _protocolParamsMinFeeB
        , cppMaxBBSize = THKD $ fromIntegral _protocolParamsMaxBlockSize
        , cppMaxTxSize = THKD $ fromIntegral _protocolParamsMaxTxSize
        , cppMaxBHSize = THKD $ fromIntegral _protocolParamsMaxBlockHeaderSize
        , cppKeyDeposit = THKD $ coin "cppKeyDeposit" $ lovelacesToInteger _protocolParamsKeyDeposit
        , cppPoolDeposit = THKD $ coin "cppPoolDeposit" $ lovelacesToInteger _protocolParamsPoolDeposit
        , cppEMax =
            THKD $
              Ledger.EpochInterval . fromIntegral $
                _protocolParamsEMax
        , cppNOpt = THKD $ fromIntegral _protocolParamsNOpt
        , cppA0 = THKD $ rational "cppA0" _protocolParamsA0
        , cppRho = THKD $ rational "cppRho" _protocolParamsRho
        , cppTau = THKD $ rational "cppTau" _protocolParamsTau
        , cppProtocolVersion =
            Ledger.ProtVer
              { Ledger.pvMajor = version _protocolParamsProtocolMajorVer
              , Ledger.pvMinor = fromIntegral _protocolParamsProtocolMinorVer
              }
        , cppMinPoolCost = THKD $ coin "cppMinPoolCost" $ lovelacesToInteger _protocolParamsMinPoolCost
        , cppCoinsPerUTxOByte = THKD $ Api.L.CoinPerByte $ coin "cppCoinsPerUTxOByte" $ lovelacesToInteger _protocolParamsCoinsPerUtxoSize
        , cppCostModels =
            THKD $
              Ledger.mkCostModels $
                Map.fromList $
                  Map.foldlWithKey'
                    ( \acc k x -> case k of
                        Blockfrost.PlutusV1 -> costModel Ledger.PlutusV1 (fromInteger <$> x) : acc
                        Blockfrost.PlutusV2 -> costModel Ledger.PlutusV2 (fromInteger <$> x) : acc
                        Blockfrost.PlutusV3 -> costModel Ledger.PlutusV3 (fromInteger <$> x) : acc
                        -- Plutus V4 is not in the Conway era. The others have no cost model.
                        _ -> acc
                    )
                    []
                    costModels
        , cppPrices = THKD $ Ledger.Prices {Ledger.prSteps = rational "price of steps" _protocolParamsPriceStep, Ledger.prMem = rational "price of memory" _protocolParamsPriceMem}
        , cppMaxTxExUnits = THKD $ exUnits _protocolParamsMaxTxExSteps _protocolParamsMaxTxExMem
        , cppMaxBlockExUnits = THKD $ exUnits _protocolParamsMaxBlockExSteps _protocolParamsMaxBlockExMem
        , cppMaxValSize = THKD $ fromIntegral $ Blockfrost.unQuantity _protocolParamsMaxValSize
        , cppCollateralPercentage = THKD $ fromIntegral _protocolParamsCollateralPercent
        , cppMaxCollateralInputs = THKD $ fromIntegral _protocolParamsMaxCollateralInputs
        , cppPoolVotingThresholds =
            THKD $
              Ledger.PoolVotingThresholds
                { pvtPPSecurityGroup = rational "pvtPPSecurityGroup" $ required "pvtppSecurityGroup" _protocolParamsPvtppSecurityGroup
                , pvtMotionNoConfidence = rational "pvtMotionNoConfidence" $ required "pvtMotionNoConfidence" _protocolParamsPvtMotionNoConfidence
                , pvtHardForkInitiation = rational "pvtHardForkInitiation" $ required "pvtHardForkInitiation" _protocolParamsPvtHardForkInitiation
                , pvtCommitteeNormal = rational "pvtCommitteeNormal" $ required "pvtCommitteeNormal" _protocolParamsPvtCommitteeNormal
                , pvtCommitteeNoConfidence = rational "pvtCommitteeNoConfidence" $ required "pvtCommitteeNoConfidence" _protocolParamsPvtCommitteeNoConfidence
                }
        , cppDRepVotingThresholds =
            THKD $
              Ledger.DRepVotingThresholds
                { dvtUpdateToConstitution = rational "dvtUpdateToConstitution" $ required "dvtUpdateToConstitution" _protocolParamsDvtUpdateToConstitution
                , dvtTreasuryWithdrawal = rational "dvtTreasuryWithdrawal" $ required "dvtTreasuryWithdrawal" _protocolParamsDvtTreasuryWithdrawal
                , dvtPPTechnicalGroup = rational "dvtPPTechnicalGroup" $ required "dvtPPTechnicalGroup" _protocolParamsDvtPPTechnicalGroup
                , dvtPPNetworkGroup = rational "dvtPPNetworkGroup" $ required "dvtPPNetworkGroup" _protocolParamsDvtPPNetworkGroup
                , dvtPPGovGroup = rational "dvtPPGovGroup" $ required "dvtPPGovGroup" _protocolParamsDvtPPGovGroup
                , dvtPPEconomicGroup = rational "dvtPPEconomicGroup" $ required "dvtPPEconomicGroup" _protocolParamsDvtPPEconomicGroup
                , dvtMotionNoConfidence = rational "dvtMotionNoConfidence" $ required "dvtMotionNoConfidence" _protocolParamsDvtMotionNoConfidence
                , dvtHardForkInitiation = rational "dvtHardForkInitiation" $ required "dvtHardForkInitiation" _protocolParamsDvtHardForkInitiation
                , dvtCommitteeNormal = rational "dvtCommitteeNormal" $ required "dvtCommitteeNormal" _protocolParamsDvtCommitteeNormal
                , dvtCommitteeNoConfidence = rational "dvtCommitteeNoConfidence" $ required "dvtCommitteeNoConfidence" _protocolParamsDvtCommitteeNoConfidence
                }
        , cppCommitteeMinSize = THKD $ fromIntegral $ unQuantity $ required "committeeMinSize" _protocolParamsCommitteeMinSize
        , cppCommitteeMaxTermLength = THKD (Ledger.EpochInterval $ fromIntegral $ unQuantity $ required "committeeMaxTermLength" _protocolParamsCommitteeMaxTermLength)
        , cppGovActionLifetime = THKD (Ledger.EpochInterval $ fromIntegral $ unQuantity $ required "govActionLifetime" _protocolParamsGovActionLifetime)
        , cppGovActionDeposit = THKD $ coin "cppGovActionDeposit" $ fromIntegral $ lovelacesToInteger $ required "govActionDeposit" _protocolParamsGovActionDeposit
        , cppDRepDeposit = THKD $ coin "cppDRepDeposit" $ fromIntegral $ lovelacesToInteger $ required "drepDeposit" _protocolParamsDrepDeposit
        , cppDRepActivity = THKD (Ledger.EpochInterval $ fromIntegral $ unQuantity $ required "drepActivity" _protocolParamsDrepActivity)
        , cppMinFeeRefScriptCostPerByte = THKD $ rational "cppMinFeeRefScriptCostPerByte" $ required "minFeeRefScriptCostPerByte" _protocolParamsMinFeeRefScriptCostPerByte
        }

  costModels = Blockfrost.unCostModelsRaw _protocolParamsCostModelsRaw
  exUnits steps mem =
    Ledger.OrdExUnits
      Ledger.ExUnits
        { Ledger.exUnitsSteps = int steps
        , Ledger.exUnitsMem = int mem
        }
  int :: Num a => Blockfrost.Quantity -> a
  int = fromInteger . unQuantity
  coinPerByte name = Api.L.CoinPerByte . coin name . unQuantity
  rational :: Ledger.BoundedRational r => Text -> Rational -> r
  rational = rationalFrom "Blockfrost"
  coin = coinFrom "Blockfrost"
  costModel = costModelFrom "Blockfrost"
  version = versionFrom "Blockfrost"
  required :: Text -> Maybe a -> a
  required = requiredFrom "Blockfrost"

blockfrostStakePools :: Blockfrost.Project -> IO (Set (Api.Hash Api.StakePoolKey))
blockfrostStakePools proj = do
  {- 'Blockfrost.listPools' doesn't actually return all pools, only the first 100 or so.
  Have to handle paging manually for all. -}
  stkPools <- handleBlockfrostError locationIdent
    <=< Blockfrost.runBlockfrost proj
      . Blockfrost.allPages
    $ \paged -> Blockfrost.listPools' paged Blockfrost.Ascending
  -- The pool ids returned by blockfrost are in bech32.
  let poolIdsEith =
        traverse
          (Api.deserialiseFromBech32 @(Api.Hash Api.StakePoolKey) . Blockfrost.unPoolId)
          stkPools
  case poolIdsEith of
    -- Deserialization failure shouldn't happen on blockfrost returned pool id.
    Left err -> throwIO . BlpvDeserializeFailure locationIdent $ DeserializeErrorBech32 err
    Right has -> pure $ Set.fromList has
 where
  locationIdent = "ListPools"

blockfrostSystemStart :: Blockfrost.Project -> IO CTime.SystemStart
blockfrostSystemStart proj = do
  genesisParams <- Blockfrost.runBlockfrost proj Blockfrost.getLedgerGenesis >>= handleBlockfrostError "LedgerGenesis"
  pure . CTime.SystemStart . Time.posixSecondsToUTCTime $ Blockfrost._genesisSystemStart genesisParams

blockfrostEraHistory :: Blockfrost.Project -> IO Api.EraHistory
blockfrostEraHistory proj = do
  eraSumms <- Blockfrost.runBlockfrost proj Blockfrost.getNetworkEras >>= handleBlockfrostError "EraHistory"
  maybe (throwIO $ BlpvIncorrectEraHistoryLength eraSumms) pure $ parseEraHist mkEra eraSumms
 where
  mkBound Blockfrost.NetworkEraBound {_boundEpoch, _boundSlot, _boundTime} =
    Ouroboros.Bound
      { boundTime = CTime.RelativeTime _boundTime
      , boundSlot = CSlot.SlotNo $ fromIntegral _boundSlot
      , boundEpoch = CSlot.EpochNo $ fromIntegral _boundEpoch
      , boundNextPerasRound = 0
      }
  mkEraParams Blockfrost.NetworkEraParameters {_parametersEpochLength, _parametersSlotLength, _parametersSafeZone} =
    Ouroboros.EraParams
      { eraEpochSize = CSlot.EpochSize $ fromIntegral _parametersEpochLength
      , eraSlotLength = CTime.mkSlotLength _parametersSlotLength
      , eraSafeZone = Ouroboros.StandardSafeZone _parametersSafeZone
      , eraGenesisWin = fromIntegral _parametersSafeZone -- TODO: Get it from provider? It is supposed to be 3k/f where k is security parameter (at present 2160) and f is active slot coefficient. Usually ledger set the safe zone size such that it guarantees at least k blocks...
      , eraPerasRoundLength = Ouroboros.NoPerasEnabled
      }
  mkEra Blockfrost.NetworkEraSummary {_networkEraStart, _networkEraEnd, _networkEraParameters} =
    Ouroboros.EraSummary
      { eraStart = mkBound _networkEraStart
      , eraEnd = Ouroboros.EraEnd $ mkBound _networkEraEnd
      , eraParams = mkEraParams _networkEraParameters
      }

-------------------------------------------------------------------------------
-- Datum lookup
-------------------------------------------------------------------------------

blockfrostLookupDatum :: Blockfrost.Project -> GYLookupDatum
blockfrostLookupDatum p dh = do
  datumMaybe <-
    handler
      <=< Blockfrost.runBlockfrost p
        . Blockfrost.getScriptDatum
        . Blockfrost.DatumHash
        . Text.pack
        . show
      $ datumHashToPlutus dh
  mapM
    ( \(Blockfrost.ScriptDatum v) -> case fromJson @Plutus.BuiltinData (Aeson.encode v) of
        Left err -> throwIO $ BlpvDeserializeFailure locationIdent err
        Right bd -> pure $ datumFromPlutus' bd
    )
    datumMaybe
 where
  -- This particular error is fine in this case, we can just return 'Nothing'.
  handler (Left (Blockfrost.BlockfrostNotFound _)) = pure Nothing
  handler other = handleBlockfrostError locationIdent $ Just <$> other
  locationIdent = "LookupDatum"

-------------------------------------------------------------------------------
-- Account info
-------------------------------------------------------------------------------

blockfrostStakeAddressInfo :: Blockfrost.Project -> GYStakeAddress -> IO (Maybe GYStakeAddressInfo)
blockfrostStakeAddressInfo p saddr = do
  Blockfrost.runBlockfrost p (Blockfrost.getAccount (Blockfrost.mkAddress $ stakeAddressToText saddr)) >>= handler
 where
  -- This particular error is fine.
  handler (Left (Blockfrost.BlockfrostNotFound _)) = pure Nothing
  handler other =
    handleBlockfrostError "Account" $
      other <&> \accInfo ->
        if Blockfrost._accountInfoActive accInfo
          then
            Just $
              GYStakeAddressInfo
                { gyStakeAddressInfoDelegatedPool = Blockfrost._accountInfoPoolId accInfo >>= stakePoolIdFromTextMaybe . Blockfrost.unPoolId
                , gyStakeAddressInfoAvailableRewards = fromInteger $ lovelacesToInteger $ Blockfrost._accountInfoWithdrawableAmount accInfo
                }
          else Nothing

-------------------------------------------------------------------------------
-- Governance
-------------------------------------------------------------------------------

blockfrostGovState :: Blockfrost.Project -> IO (Maybe GYGovState)
blockfrostGovState _env = throwIO $ GYProviderUnsupportedOperation "Blockfrost" "fetching the governance state"

blockfrostDRepState :: Blockfrost.Project -> GYCredential 'GYKeyRoleDRep -> IO (Maybe GYDRepState)
blockfrostDRepState _p _c = throwIO $ GYProviderUnsupportedOperation "Blockfrost" "fetching the DRep state"

blockfrostDRepsState :: Blockfrost.Project -> Set.Set (GYCredential 'GYKeyRoleDRep) -> IO (Map.Map (GYCredential 'GYKeyRoleDRep) (Maybe GYDRepState))
blockfrostDRepsState _p _cs = throwIO $ GYProviderUnsupportedOperation "Blockfrost" "fetching the DReps state"

blockfrostConstitution :: Blockfrost.Project -> IO GYConstitution
blockfrostConstitution _p = throwIO $ GYProviderUnsupportedOperation "Blockfrost" "fetching the constitution"

blockfrostProposals :: Blockfrost.Project -> Set GYGovActionId -> IO (Seq.Seq GYGovActionState)
blockfrostProposals _p _actionIds = throwIO $ GYProviderUnsupportedOperation "Blockfrost" "fetching the proposals"

blockfrostMempoolTxs :: Blockfrost.Project -> IO [GYTx]
blockfrostMempoolTxs _p = throwIO $ GYProviderUnsupportedOperation "Blockfrost" "fetching the mempool transactions" -- Blockfrost only provides transaction hashes, whereas we need complete transaction details.

-------------------------------------------------------------------------------
-- Auxiliary functions
-------------------------------------------------------------------------------

{- | Constructs a Blockfrost client with a custom URL.
The custom URL should be the base URL for the Blockfrost instance (e.g., "http://localhost:3000").
The client adds @/api/v0@ to it, so that is dropped if the URL already ends in it.
-}
networkIdToProjectCustom ::
  -- | The custom Blockfrost URL.
  Text ->
  -- | The Blockfrost project identifier (API key).
  Text ->
  Blockfrost.Project
networkIdToProjectCustom url pid =
  Blockfrost.Project
    { projectEnv = customUrl
    , projectId = pid
    }
 where
  withoutSlash = Text.dropWhileEnd (== '/')
  trimmed = withoutSlash $ Text.strip url
  baseUrl = Text.unpack . maybe trimmed withoutSlash $ Text.stripSuffix "/api/v0" trimmed
  -- The client would show the whole URL in its error, and with it a key that is a part of it.
  customUrl = case parseBaseUrl baseUrl of
    Just _ -> Blockfrost.CustomURL baseUrl
    Nothing -> error "The URL of the service with the Blockfrost API is not valid"

datumHashFromBlockfrost :: Blockfrost.DatumHash -> Either SomeDeserializeError GYDatumHash
datumHashFromBlockfrost = first (DeserializeErrorHex . Text.pack) . datumHashFromHexE . Text.unpack . Blockfrost.unDatumHash

datumFromBlockfrostCBOR :: Blockfrost.ScriptDatumCBOR -> Either SomeDeserializeError GYDatum
datumFromBlockfrostCBOR d = do
  bs <- fromEither $ BS16.decode $ Text.encodeUtf8 t
  api <- fromEither $ Api.deserialiseFromCBOR Api.AsHashableScriptData bs
  return $ datumFromApi' api
 where
  t = Blockfrost._scriptDatumCborCbor d
  e = DeserializeErrorHex t

  fromEither :: Either e a -> Either SomeDeserializeError a
  fromEither = first $ const e

outDatumFromBlockfrost :: Maybe Blockfrost.DatumHash -> Maybe Blockfrost.InlineDatum -> Either SomeDeserializeError GYOutDatum
outDatumFromBlockfrost mdh mind = do
  mdh' <- mapM datumHashFromBlockfrost mdh
  mind' <- mapM (datumFromBlockfrostCBOR . Blockfrost.unInlineDatum) mind
  return $ case (mind', mdh') of
    (Just ind, _) -> GYOutDatumInline ind
    (Nothing, Just h) -> GYOutDatumHash h
    (Nothing, Nothing) -> GYOutDatumNone

lookupScriptHash :: Blockfrost.ScriptHash -> Blockfrost.BlockfrostClient (Maybe GYAnyScript)
lookupScriptHash h = do
  t <- Blockfrost._scriptType <$> Blockfrost.getScript h
  case t of
    Blockfrost.Timelock -> do
      mjson <- Blockfrost._scriptJsonJson <$> Blockfrost.getScriptJSON h
      case mjson of
        Nothing -> return Nothing
        Just json -> return $ GYSimpleScript <$> simpleScriptFromJSON json
    _ -> do
      mcbor <- Blockfrost._scriptCborCbor <$> Blockfrost.getScriptCBOR h
      case mcbor of
        Nothing -> return Nothing
        Just cbor -> return $ case t of
          Blockfrost.PlutusV1 -> GYPlutusScript <$> scriptFromCBOR @'PlutusV1 cbor
          Blockfrost.PlutusV2 -> GYPlutusScript <$> scriptFromCBOR @'PlutusV2 cbor
          Blockfrost.PlutusV3 -> GYPlutusScript <$> scriptFromCBOR @'PlutusV3 cbor
          Blockfrost.PlutusV4 -> GYPlutusScript <$> scriptFromCBOR @'PlutusV4 cbor

lookupScriptHashIO :: Blockfrost.Project -> Maybe Blockfrost.ScriptHash -> IO (Maybe GYAnyScript)
lookupScriptHashIO _ Nothing = return Nothing
lookupScriptHashIO p (Just h) = do
  e <- Blockfrost.runBlockfrost p $ lookupScriptHash h
  handleBlockfrostError "lookupScriptHash" e
