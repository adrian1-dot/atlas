module GeniusYield.Providers.Hydra (
  HydraApiEnv,
  newHydraApiEnv,
  HydraProviderException (..),
  hydraSubmitTx,
  hydraSubmitAnswer,
  hydraProtocolParameters,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Ledger.Core qualified as Ledger (PParams)
import Control.Monad (join, when)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson (parseMaybe)
import Data.ByteString.Lazy qualified as BSL
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import GeniusYield.Imports (Exception, throwIO)
import GeniusYield.Providers.Common (
  GYProviderException (..),
  SubmitTxException (..),
  newServantClientEnv,
 )
import GeniusYield.Types
import Network.WebSockets qualified as WS
import Servant.API (
  Get,
  JSON,
  (:>),
 )
import Servant.Client (
  BaseUrl (..),
  ClientEnv,
  ClientError,
  ClientM,
  Scheme (Https),
  baseUrl,
  client,
  runClientM,
 )
import System.Timeout (timeout)

newtype HydraApiEnv = HydraApiEnv {clientEnv :: ClientEnv}

{- | Returns a new 'HydraApiEnv' given the base url to query from.

>>> env <- newHydraApiEnv "http://localhost:4002"

An @https@ url is not supported, because transactions are submitted over a websocket without TLS.
-}
newHydraApiEnv :: String -> IO HydraApiEnv
newHydraApiEnv url = do
  env <- newServantClientEnv url
  when (baseUrlScheme (baseUrl env) == Https) . throwIO $ GYProviderUnsupportedOperation "Hydra" "https URLs"
  pure $ HydraApiEnv env

-- | Exceptions.
data HydraProviderException
  = -- | Error from the Hydra API.
    HydraApiError !Text !(Either ClientError Text)
  | -- | Unable to decode response given by Hydra under Websocket connection.
    HydraWebsocketDecodeError
      -- | Received response.
      !Text
  | {- | The head did not say in time whether it accepts the transaction. It may still do so, so check for the
    transaction before you replace it. The head rejects it if it is submitted again, even if it was accepted.
    -}
    HydraNoSubmitAnswer !GYTxId
  deriving stock (Eq, Show)
  deriving anyclass Exception

{-# INLINEABLE runHydraClient #-}
runHydraClient :: HydraApiEnv -> ClientM a -> IO (Either ClientError a)
runHydraClient (HydraApiEnv cEnv) c = runClientM c cEnv

{-# INLINEABLE handleHydraError #-}
handleHydraError :: Text -> Either ClientError a -> IO a
handleHydraError locationInfo =
  either
    (throwIO . HydraApiError locationInfo . Left)
    pure

processWSResponse :: Aeson.FromJSON a => Text -> IO a
processWSResponse msg =
  case Aeson.eitherDecode (BSL.fromStrict $ TE.encodeUtf8 msg) of
    Left err -> throwIO . HydraWebsocketDecodeError $ "error: " <> Text.pack err <> " while processing message: " <> msg
    Right a -> pure a

type HydraApi = "protocol-parameters" :> Get '[JSON] (Ledger.PParams (LedgerEra Exp.ConwayEra))

protocolParams :: ClientM (Ledger.PParams (LedgerEra Exp.ConwayEra))
protocolParams = client @HydraApi Proxy

hydraProtocolParameters :: HydraApiEnv -> IO ApiProtocolParameters
hydraProtocolParameters env =
  ConwayProtocolParameters <$> (runHydraClient env protocolParams >>= handleHydraError "hydraProtocolParameters")

-- | Submit a transaction to the head, and wait until the head accepts or rejects it.
hydraSubmitTx :: HydraApiEnv -> GYSubmitTx
hydraSubmitTx (baseUrl . clientEnv -> BaseUrl {..}) gyTx@(GYTx era tx) = do
  let txId = txBodyTxId $ getTxBody gyTx
      envelope :: Api.TextEnvelope
      envelope = Exp.obtainCommonConstraints era $ Api.serialiseToTextEnvelope Nothing tx
      newTxJson =
        Aeson.object
          [ "tag" Aeson..= ("NewTx" :: Text)
          , "transaction" Aeson..= envelope
          ]
      awaitAnswer conn = do
        msg <- WS.receiveData conn >>= processWSResponse
        maybe (awaitAnswer conn) pure $ hydraSubmitAnswer txId msg
  answer <- timeout answerTimeout . WS.runClient baseUrlHost baseUrlPort (baseUrlPath <> "/?history=no&snapshot-utxo=no") $ \conn -> do
    WS.sendTextData conn $ TE.decodeUtf8 $ BSL.toStrict $ Aeson.encode newTxJson
    awaitAnswer conn
  case answer of
    Nothing -> throwIO $ HydraNoSubmitAnswer txId
    Just (Left reason) -> throwIO $ SubmitTxException reason
    Just (Right ()) -> pure txId
 where
  answerTimeout = 60_000_000

{- | What a message of the head says about our transaction: that it was rejected and why, that it was accepted, or
nothing. The head sends every client the events for all transactions, and others such as confirmed snapshots.
-}
hydraSubmitAnswer :: GYTxId -> Aeson.Value -> Maybe (Either Text ())
hydraSubmitAnswer txId msg = join . flip Aeson.parseMaybe msg $ Aeson.withObject "message of the head" $ \o -> do
  tag :: Text <- o Aeson..: "tag"
  -- Not the whole message, because it can contain all UTxOs of the head.
  let reasons = Aeson.Object $ KeyMap.filterWithKey (\key _ -> key `elem` ["validationError", "reason", "drift", "stallReason"]) o
      rejected = Just . Left $ tag <> ": " <> TE.decodeUtf8 (BSL.toStrict $ Aeson.encode reasons)
      isOurs tx = (== txId) <$> tx Aeson..: "txId"
      rejectedInput = do
        ours <- o Aeson..: "clientInput" >>= (Aeson..: "transaction") >>= isOurs
        pure $ if ours then rejected else Nothing
  case tag of
    "TxValid" -> do
      validId <- o Aeson..: "transactionId"
      pure $ if validId == txId then Just $ Right () else Nothing
    "TxInvalid" -> do
      ours <- o Aeson..: "transaction" >>= isOurs
      pure $ if ours then rejected else Nothing
    "CommandFailed" -> rejectedInput
    "RejectedInputBecauseUnsynced" -> rejectedInput
    "RejectedInputBecauseBroadcastStalled" -> rejectedInput
    -- Only sent to the client whose input could not be read, and we send one input.
    "InvalidInput" -> pure rejected
    _anyOther -> pure Nothing
