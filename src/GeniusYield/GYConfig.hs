{-# LANGUAGE TemplateHaskell #-}

{- |
Module      : GeniusYield.GYConfig
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.GYConfig (
  GYCoreConfig (..),
  Confidential (..),
  GYCoreProviderInfo (..),
  GYLayer1ProviderInfo (..),
  GYLayer2ProviderInfo (..),
  GYUtxoRpcRetryConfig (..),
  withCfgProviders,
  coreConfigIO,
  coreProviderIO,
  findMaestroTokenAndNetId,
  isNodeKupo,
  isOgmiosKupo,
  isMaestro,
  isBlockfrost,
  isUtxoRpc,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.TH
import Data.Aeson.Types
import Data.ByteString.Lazy qualified as LBS
import Data.Char (toLower)
import Data.Text qualified as Text
import Data.Time (
  NominalDiffTime,
  diffUTCTime,
  getCurrentTime,
 )
import Network.GRPC.Client (KeepAlive (..), Reconnect (..), ReconnectDecision (..), ReconnectPolicy (..), ReconnectTo (..), Timeout (..), TimeoutUnit (..), TimeoutValue (TimeoutValue))
import System.Random (randomRIO)

import Cardano.Api qualified as Api

import GeniusYield.Imports
import GeniusYield.Providers.Blockfrost qualified as Blockfrost

-- import qualified GeniusYield.Providers.CachedQueryUTxOs as CachedQuery

import Data.Sequence qualified as Seq
import GeniusYield.Providers.CacheLocal
import GeniusYield.Providers.CacheMempool (augmentQueryUTxOWithMempool)
import GeniusYield.Providers.Common (GYProviderException (..), mainnetEraHist, mainnetPlutusV3CostModel, preprodEraHist, preprodPlutusV3CostModel, previewEraHist)
import GeniusYield.Providers.Hydra qualified as HydraApi
import GeniusYield.Providers.Kupo qualified as KupoApi
import GeniusYield.Providers.Maestro qualified as MaestroApi
import GeniusYield.Providers.Node (nodeGetDRepState, nodeGetDRepsState, nodeStakeAddressInfo)
import GeniusYield.Providers.Node qualified as Node
import GeniusYield.Providers.Ogmios qualified as OgmiosApi
import GeniusYield.Providers.UtxoRpc qualified as UtxoRpcApi
import GeniusYield.ReadJSON (readJSON)
import GeniusYield.Types

-- | How many seconds to keep slots cached, before refetching the data.
slotCachingTime :: NominalDiffTime
slotCachingTime = 5

{- | Era history for the 'GYUtxoRpc' provider, keyed by network.

UTxO-RPC's @ReadEraSummary@ (as served by Dolos) only reflects whatever
era-boundary records the backing node has itself locally processed since it
started tracking chain state -- it does not reconstruct the full historical
era table the way a full node or Blockfrost's @/network/eras@ does (Dolos's
own miniBF @/network/eras@ route performs this reconstruction; its
gRPC/UTxO-RPC and Ogmios interfaces do not). Atlas' era interpreter is a
fixed 7-slot (Byron..Conway) structure with no partial form, so a live
response with fewer summaries can never be parsed into one. We supply the
network's own permanent historical boundaries instead of asking the backing
node for them; see 'GeniusYield.Providers.Common.preprodEraHist' et al.

__NOTE:__ must be updated on the next hardfork, same as the fixtures it
draws on. 'GYPrivnet' has no fixed history to hardcode and is unsupported by
this provider for that reason.
-}
utxoRpcNetworkEraHistory :: GYNetworkId -> IO Api.EraHistory
utxoRpcNetworkEraHistory GYMainnet = pure $ Api.EraHistory mainnetEraHist
utxoRpcNetworkEraHistory GYTestnetPreprod = pure $ Api.EraHistory preprodEraHist
utxoRpcNetworkEraHistory GYTestnetPreview = pure $ Api.EraHistory previewEraHist
utxoRpcNetworkEraHistory GYTestnetLegacy =
  throwIO $
    userError
      "UTxO-RPC: no hardcoded era history available for GYTestnetLegacy; \
      \the UtxoRpc provider only supports GYMainnet / GYTestnetPreprod / GYTestnetPreview"
utxoRpcNetworkEraHistory (GYPrivnet _) =
  throwIO $
    userError
      "UTxO-RPC: no hardcoded era history available for a private network (GYPrivnet); \
      \the UtxoRpc provider only supports GYMainnet / GYTestnetPreprod / GYTestnetPreview"

{- | PlutusV3 cost models for the 'GYUtxoRpc' provider, keyed by network.

Dolos derives "effective" cost models for the current epoch from the wrong
protocol state, on both its minibf REST and gRPC/UTxO-RPC interfaces (same
underlying bug either way) -- see
'GeniusYield.Providers.Common.preprodPlutusV3CostModel' and upstream
<https://github.com/txpipe/dolos/issues/1274 dolos#1274>. We supply the
network's current PlutusV3 cost model instead of asking the backing node
for it, same rationale as 'utxoRpcNetworkEraHistory' above.

__NOTE:__ must be updated on the next hard fork that changes the PlutusV3
cost model. 'GYPrivnet'/'GYTestnetLegacy' have no fixed model to hardcode
and are unsupported by this provider, same as era history.
-}
utxoRpcNetworkPlutusV3CostModel :: GYNetworkId -> IO [Integer]
utxoRpcNetworkPlutusV3CostModel GYMainnet = pure mainnetPlutusV3CostModel
utxoRpcNetworkPlutusV3CostModel GYTestnetPreprod = pure preprodPlutusV3CostModel
utxoRpcNetworkPlutusV3CostModel GYTestnetPreview =
  throwIO $
    userError
      "UTxO-RPC: no hardcoded PlutusV3 cost model available for GYTestnetPreview yet; \
      \the UtxoRpc provider only supports GYMainnet / GYTestnetPreprod for cost models"
utxoRpcNetworkPlutusV3CostModel GYTestnetLegacy =
  throwIO $
    userError
      "UTxO-RPC: no hardcoded PlutusV3 cost model available for GYTestnetLegacy; \
      \the UtxoRpc provider only supports GYMainnet / GYTestnetPreprod for cost models"
utxoRpcNetworkPlutusV3CostModel (GYPrivnet _) =
  throwIO $
    userError
      "UTxO-RPC: no hardcoded PlutusV3 cost model available for a private network (GYPrivnet); \
      \the UtxoRpc provider only supports GYMainnet / GYTestnetPreprod for cost models"

-- | Newtype with a custom show instance that prevents showing the contained data.
newtype Confidential a = Confidential a
  deriving newtype (Eq, Ord, FromJSON, ToJSON)

instance Show (Confidential a) where
  showsPrec _ _ = showString "<Confidential>"

newtype MempoolCacheSettings = MempoolCacheSettings
  { mcsCacheInterval :: NominalDiffTime
  }
  deriving stock Show

$( deriveFromJSON
     defaultOptions
       { fieldLabelModifier = \fldName -> case drop 3 fldName of x : xs -> toLower x : xs; [] -> []
       , sumEncoding = UntaggedValue
       }
     ''MempoolCacheSettings
 )

newtype LocalTxSubmissionCacheSettings = LocalTxSubmissionCacheSettings
  { lcsCacheInterval :: NominalDiffTime
  }
  deriving stock Show

$( deriveFromJSON
     defaultOptions
       { fieldLabelModifier = \fldName -> case drop 3 fldName of x : xs -> toLower x : xs; [] -> []
       , sumEncoding = UntaggedValue
       }
     ''LocalTxSubmissionCacheSettings
 )

{- | Reconnect/timeout tuning for the 'GYUtxoRpc' connection. Plain numeric
fields (not the raw grapesy 'ReconnectPolicy'/'Timeout' types) so this can
ride along on 'GYCoreProviderInfo's auto-derived 'FromJSON' -- a
'ReconnectPolicy' embeds an 'IO' action and can't be JSON-derived.

The resulting policy grows the delay exponentially from
(urrcDelayLoSec, urrcDelayHiSec) by urrcExponent each attempt, capped at
urrcDelayCapSec, and retries indefinitely at the capped rate rather than
giving up after a fixed attempt count. Matches the established pattern in
this org for Dolos/UTxO-RPC consumers with no reliable orchestrator
restart backstop -- see andamioscan's watcher.go (issue #78: capped, not
attempt-limited, "giving up would silently stop indexing") and
andamio-sponsorship-sidecar's background-consolidation backoff (60s cap,
never exits on exhaustion). See
'GeniusYield.Providers.UtxoRpc.exponentialBackoff' if you specifically
want the bounded-attempts version instead (build 'UtxoRpcConfig' directly).
-}
data GYUtxoRpcRetryConfig = GYUtxoRpcRetryConfig
  { urrcExponent :: !Double
  , urrcDelayLoSec :: !Double
  , urrcDelayHiSec :: !Double
  , urrcDelayCapSec :: !Double
  , urrcTimeoutSec :: !Word
  , urrcKeepAlivePingIntervalSec :: !(Maybe Double)
  -- ^ HTTP/2 keepalive PING interval, rounded up to whole seconds.
  , urrcIdleTimeoutSec :: !(Maybe Double)
  {- ^ How long a connection may stay silent, pings included, before it is
  closed. Healthy idle connections answer the pings and stay open.
  Without this and the ping interval, keep-alive is off.
  -}
  }
  deriving stock Show

$( deriveFromJSON
     defaultOptions
       { fieldLabelModifier = \fldName -> case drop 4 fldName of x : xs -> toLower x : xs; [] -> []
       , sumEncoding = UntaggedValue
       }
     ''GYUtxoRpcRetryConfig
 )

{- | Exponential backoff that grows from @(lo, hi)@ by @exponent@ each
attempt, clamped to @capSec@, and retries indefinitely at the capped rate
-- unlike 'GeniusYield.Providers.UtxoRpc.exponentialBackoff', this never
reaches 'DontReconnect'. Suitable for a long-lived connection that should
keep trying to recover from an outage of any length, not just a handful
of attempts.
-}
cappedIndefiniteBackoff ::
  (Int -> IO ()) ->
  Double ->
  (Double, Double) ->
  Double ->
  ReconnectPolicy
cappedIndefiniteBackoff waitFor e = go
 where
  go :: (Double, Double) -> Double -> ReconnectPolicy
  go (lo, hi) capSec = ReconnectPolicy $ do
    delay <- randomRIO (lo, hi)
    waitFor $ round $ delay * 1_000_000
    pure $
      DoReconnect
        Reconnect
          { reconnectTo = ReconnectToOriginal
          , onReconnect = Nothing
          , nextPolicy = go (min capSec (lo * e), min capSec (hi * e)) capSec
          }

{- | Keep-alive settings from a ping interval and a limit on how long an
unresponsive connection is kept, both in seconds.

grapesy only takes whole seconds and measures the limit from the ping, so
the interval is subtracted from it. With just the limit, half of it is used
as the interval. With just the interval, the limit is gRPC's usual 20s
after the ping.
-}
keepAliveSettings :: Maybe Double -> Maybe Double -> Maybe KeepAlive
keepAliveSettings mInterval mLimit = case (mInterval, mLimit) of
  (Nothing, Nothing) -> Nothing
  (Just interval, Nothing) -> Just $ mk interval 20
  (Just interval, Just limit) -> Just $ mk interval (limit - interval)
  (Nothing, Just limit) -> Just $ mk (limit / 2) (limit / 2)
 where
  mk interval window = KeepAlive {keepAliveInterval = wholeSeconds interval, keepAliveAckWindow = wholeSeconds window}
  wholeSeconds = max 1 . ceiling

{- |
The supported providers for layer 1. The options are:

- Local node.socket along with Kupo
- Ogmios node instance along with Kupo
- Maestro blockchain API, provided its API token.
- A service with the Blockfrost API at the given URL (e.g., self-hosted), with optional API key.
- UTxO-RPC, as served by e.g. Dolos.

In JSON format, this essentially corresponds to:

= { socketPath: FilePath, kupoUrl: string, mempoolCache: { cacheInterval: number }, localTxSubmissionCache: { cacheInterval: number } }
| { ogmiosUrl: string, kupoUrl: string, mempoolCache: { cacheInterval: number }, localTxSubmissionCache: { cacheInterval: number } }
| { maestroToken: string, turboSubmit: boolean }
| { blockfrostUrl: string, maybeBlockfrostKey?: string }
| { utxoRpcHost: string, utxoRpcPort: number, utxoRpcUseTls: boolean, utxoRpcRetry?: GYUtxoRpcRetryConfig }

The constructor tags don't need to appear in the JSON.
-}
data GYLayer1ProviderInfo
  = GYNodeKupo {cpiSocketPath :: !FilePath, cpiKupoUrl :: !Text, cpiMempoolCache :: !(Maybe MempoolCacheSettings), cpiLocalTxSubmissionCache :: !(Maybe LocalTxSubmissionCacheSettings)}
  | GYOgmiosKupo {cpiOgmiosUrl :: !Text, cpiKupoUrl :: !Text, cpiMempoolCache :: !(Maybe MempoolCacheSettings), cpiLocalTxSubmissionCache :: !(Maybe LocalTxSubmissionCacheSettings)}
  | GYMaestro {cpiMaestroToken :: !(Confidential Text), cpiTurboSubmit :: !(Maybe Bool)}
  | GYBlockfrostCustom {cpiBlockfrostUrl :: !Text, cpiMaybeBlockfrostKey :: !(Maybe (Confidential Text))}
  | GYUtxoRpc {cpiUtxoRpcHost :: !Text, cpiUtxoRpcPort :: !Int, cpiUtxoRpcUseTls :: !Bool, cpiUtxoRpcRetry :: !(Maybe GYUtxoRpcRetryConfig)}
  deriving stock Show

-- Ends the declaration group, so that the splice below can see the type.
$(pure [])

instance FromJSON GYLayer1ProviderInfo where
  parseJSON (Object o)
    | KeyMap.member "blockfrostKey" o =
        fail
          "\"blockfrostKey\" is no longer supported, because the hosted service at blockfrost.io is shutting down. \
          \Use \"blockfrostUrl\", with an optional \"maybeBlockfrostKey\", for another service with the Blockfrost API, \
          \or a different provider"
  parseJSON v =
    $( mkParseJSON
         defaultOptions
           { fieldLabelModifier = \fldName -> case drop 3 fldName of x : xs -> toLower x : xs; [] -> []
           , sumEncoding = UntaggedValue
           }
         ''GYLayer1ProviderInfo
     )
      v

{- |
The supported providers for layer 2. There is one:

- Hydra head node along with a Kupo that follows the head. What these do not provide comes from the layer 1 provider.

In JSON format, this essentially corresponds to:

= { hydraHeadNodeUrl: string, hydraKupoUrl: string, layer1ProviderInfo: GYLayer1ProviderInfo }

The constructor tags don't need to appear in the JSON.
-}
data GYLayer2ProviderInfo
  = GYHydraNodeKupo {l2piHydraHeadNodeUrl :: !Text, l2piHydraKupoUrl :: !Text, l2piLayer1ProviderInfo :: !GYLayer1ProviderInfo}
  deriving stock Show

$( deriveFromJSON
     defaultOptions
       { fieldLabelModifier = \fldName -> case drop 4 fldName of x : xs -> toLower x : xs; [] -> []
       , sumEncoding = UntaggedValue
       }
     ''GYLayer2ProviderInfo
 )

-- | The provider to use, for layer 1 or for layer 2. In JSON, it looks like the provider itself.
data GYCoreProviderInfo
  = GYCoreLayer1ProviderInfo GYLayer1ProviderInfo
  | GYCoreLayer2ProviderInfo GYLayer2ProviderInfo
  deriving stock Show

instance FromJSON GYCoreProviderInfo where
  parseJSON v = case v of
    Object o | KeyMap.member "hydraHeadNodeUrl" o -> GYCoreLayer2ProviderInfo <$> parseJSON v
    _anyOther -> GYCoreLayer1ProviderInfo <$> parseJSON v

coreProviderIO :: FilePath -> IO GYCoreProviderInfo
coreProviderIO = readJSON

isNodeKupo :: GYCoreProviderInfo -> Bool
isNodeKupo (GYCoreLayer1ProviderInfo GYNodeKupo {}) = True
isNodeKupo _ = False

isOgmiosKupo :: GYCoreProviderInfo -> Bool
isOgmiosKupo (GYCoreLayer1ProviderInfo GYOgmiosKupo {}) = True
isOgmiosKupo _ = False

isMaestro :: GYCoreProviderInfo -> Bool
isMaestro (GYCoreLayer1ProviderInfo GYMaestro {}) = True
isMaestro _ = False

isBlockfrost :: GYCoreProviderInfo -> Bool
isBlockfrost (GYCoreLayer1ProviderInfo GYBlockfrostCustom {}) = True
isBlockfrost _ = False

isUtxoRpc :: GYCoreProviderInfo -> Bool
isUtxoRpc (GYCoreLayer1ProviderInfo GYUtxoRpc {}) = True
isUtxoRpc _ = False

findMaestroTokenAndNetId :: [GYCoreConfig] -> IO (Text, GYNetworkId)
findMaestroTokenAndNetId configs = do
  let config = find (isMaestro . cfgCoreProvider) configs
  case config of
    Nothing -> throwIO $ userError "Missing Maestro Configuration"
    Just conf -> do
      let netId = cfgNetworkId conf
      case cfgCoreProvider conf of
        GYCoreLayer1ProviderInfo (GYMaestro (Confidential token) _) -> return (token, netId)
        _ -> throwIO $ userError "Missing Maestro Token"

{- |
The config to initialize the GY framework with.
Should include information on the providers to use, as well as the network id.

In JSON format, this essentially corresponds to:

= { coreProvider: GYCoreProviderInfo, networkId: NetworkId, logging: [GYLogScribeConfig], utxoCacheEnable: boolean }
-}
data GYCoreConfig = GYCoreConfig
  { cfgCoreProvider :: !GYCoreProviderInfo
  , cfgNetworkId :: !GYNetworkId
  , cfgLogging :: ![GYLogScribeConfig]
  -- ^ List of scribes to register.
  , cfgLogTiming :: !(Maybe Bool)
  -- ^ Optional switch to enable timing and logging of requests sent to provider.
  }
  -- , cfgUtxoCacheEnable :: !Bool

  deriving stock Show

$( deriveFromJSON
     defaultOptions
       { fieldLabelModifier = \fldName -> case drop 3 fldName of x : xs -> toLower x : xs; [] -> []
       }
     ''GYCoreConfig
 )

coreConfigIO :: FilePath -> IO GYCoreConfig
coreConfigIO file = do
  bs <- LBS.readFile file
  case Aeson.eitherDecode' bs of
    Left err -> throwIO $ userError err
    Right cfg -> pure cfg

nodeConnectInfo :: FilePath -> GYNetworkId -> Api.LocalNodeConnectInfo
nodeConnectInfo path netId = Node.networkIdToLocalNodeConnectInfo netId path

withCfgProviders :: GYCoreConfig -> GYLogNamespace -> (GYProviders -> IO a) -> IO a
withCfgProviders config ns f = case cfgCoreProvider config of
  GYCoreLayer1ProviderInfo l1 -> withLayer1Providers l1 id config ns f
  GYCoreLayer2ProviderInfo (GYHydraNodeKupo headNodeUrl kupoUrl l1) -> do
    hEnv <- HydraApi.newHydraApiEnv $ Text.unpack headNodeUrl
    kEnv <- KupoApi.newKupoApiEnv $ Text.unpack kupoUrl
    let inHead providers =
          providers
            { gyGetParameters = (gyGetParameters providers) {gyGetProtocolParameters' = HydraApi.hydraProtocolParameters hEnv}
            , gyQueryUTxO = KupoApi.kupoQueryUtxo kEnv
            , gyLookupDatum = KupoApi.kupoLookupDatum kEnv
            , gySubmitTx = HydraApi.hydraSubmitTx hEnv
            , gyAwaitTxConfirmed = KupoApi.kupoAwaitTxConfirmed kEnv
            }
    withLayer1Providers l1 inHead config ns f

withLayer1Providers ::
  GYLayer1ProviderInfo ->
  -- | What to replace in the providers.
  (GYProviders -> GYProviders) ->
  GYCoreConfig ->
  GYLogNamespace ->
  (GYProviders -> IO a) ->
  IO a
withLayer1Providers
  layer1Provider
  adapt
  GYCoreConfig
    { cfgNetworkId
    , cfgLogging
    , cfgLogTiming
    }
  ns
  f =
    case layer1Provider of
      GYNodeKupo path kupoUrl mmempoolCache mlocalTxSubCache -> do
        let info = nodeConnectInfo path cfgNetworkId
        kEnv <- KupoApi.newKupoApiEnv $ Text.unpack kupoUrl

        nodeSlotActions <-
          makeSlotActions
            slotCachingTime
            (Node.nodeGetSlotOfCurrentBlock info)

        nodeGetParams <-
          Node.nodeGetParameters info

        queryUtxo <- case mmempoolCache of
          Nothing ->
            pure $ KupoApi.kupoQueryUtxo kEnv
          Just (MempoolCacheSettings cacheInterval) ->
            augmentQueryUTxOWithMempool
              (KupoApi.kupoQueryUtxo kEnv)
              (Node.nodeMempoolTxs info)
              cacheInterval

        (queryUtxo', submitTx) <- case mlocalTxSubCache of
          Nothing ->
            pure
              ( queryUtxo
              , Node.nodeSubmitTx info
              )
          Just (LocalTxSubmissionCacheSettings cacheInterval) -> do
            locallySubmittedTxsVar <-
              mkLocallySubmittedTxsVar cacheInterval

            let augmentedSubmitTx =
                  augmentTxSubmission
                    (Node.nodeSubmitTx info)
                    locallySubmittedTxsVar

            pure
              ( augmentQueryUTxOWithLocalSubmission
                  queryUtxo
                  locallySubmittedTxsVar
              , augmentedSubmitTx
              )

        runProviders $ \gyLog' ->
          GYProviders
            { gyGetParameters = nodeGetParams
            , gySlotActions = nodeSlotActions
            , gyQueryUTxO = queryUtxo'
            , gyLookupDatum = KupoApi.kupoLookupDatum kEnv
            , gySubmitTx = submitTx
            , gyAwaitTxConfirmed = KupoApi.kupoAwaitTxConfirmed kEnv
            , gyGetStakeAddressInfo = nodeStakeAddressInfo info
            , gyGetGovState = Node.nodeGetGovState info
            , gyGetDRepState = nodeGetDRepState info
            , gyGetDRepsState = nodeGetDRepsState info
            , gyGetStakePools = Node.nodeStakePools info
            , gyGetConstitution = Node.nodeConstitution info
            , gyGetProposals = Node.nodeProposals info
            , gyGetMempoolTxs = Node.nodeMempoolTxs info
            , gyLog'
            }
      GYOgmiosKupo ogmiosUrl kupoUrl mmempoolCache mlocalTxSubCache -> do
        oEnv <- OgmiosApi.newOgmiosApiEnv $ Text.unpack ogmiosUrl
        kEnv <- KupoApi.newKupoApiEnv $ Text.unpack kupoUrl
        ogmiosSlotActions <- makeSlotActions slotCachingTime $ OgmiosApi.ogmiosGetSlotOfCurrentBlock oEnv
        ogmiosGetParams <-
          makeGetParameters
            (OgmiosApi.ogmiosProtocolParameters oEnv)
            (OgmiosApi.ogmiosStartTime oEnv)
            (OgmiosApi.ogmiosEraSummaries oEnv)
            (OgmiosApi.ogmiosGetSlotOfCurrentBlock oEnv)
        queryUtxo <- case mmempoolCache of
          Nothing -> pure $ KupoApi.kupoQueryUtxo kEnv
          Just (MempoolCacheSettings cacheInterval) -> do
            augmentQueryUTxOWithMempool (KupoApi.kupoQueryUtxo kEnv) (OgmiosApi.ogmiosMempoolTxsWs oEnv) cacheInterval
        (queryUtxo', submitTx) <- case mlocalTxSubCache of
          Nothing -> pure (queryUtxo, OgmiosApi.ogmiosSubmitTx oEnv)
          Just (LocalTxSubmissionCacheSettings cacheInterval) -> do
            locallySubmittedTxsVar <- mkLocallySubmittedTxsVar cacheInterval
            let augmentedSubmitTx = augmentTxSubmission (OgmiosApi.ogmiosSubmitTx oEnv) locallySubmittedTxsVar
            pure (augmentQueryUTxOWithLocalSubmission queryUtxo locallySubmittedTxsVar, augmentedSubmitTx)
        runProviders $ \gyLog' ->
          GYProviders
            { gyGetParameters = ogmiosGetParams
            , gySlotActions = ogmiosSlotActions
            , gyQueryUTxO = queryUtxo'
            , gyLookupDatum = KupoApi.kupoLookupDatum kEnv
            , gySubmitTx = submitTx
            , gyAwaitTxConfirmed = KupoApi.kupoAwaitTxConfirmed kEnv
            , gyGetStakeAddressInfo = OgmiosApi.ogmiosStakeAddressInfo oEnv
            , gyGetGovState = OgmiosApi.ogmiosGovState oEnv
            , gyGetDRepState = OgmiosApi.ogmiosGetDRepState oEnv
            , gyGetDRepsState = OgmiosApi.ogmiosGetDRepsState oEnv
            , gyGetStakePools = OgmiosApi.ogmiosStakePools oEnv
            , gyGetConstitution = OgmiosApi.ogmiosConstitution oEnv
            , gyGetProposals = OgmiosApi.ogmiosProposals oEnv
            , gyGetMempoolTxs = OgmiosApi.ogmiosMempoolTxsWs oEnv
            , gyLog'
            }
      GYMaestro (Confidential apiToken) turboSubmit -> do
        maestroApiEnv <- MaestroApi.networkIdToMaestroEnv apiToken cfgNetworkId
        maestroSlotActions <- makeSlotActions slotCachingTime $ MaestroApi.maestroGetSlotOfCurrentBlock maestroApiEnv
        maestroGetParams <-
          makeGetParameters
            (MaestroApi.maestroProtocolParams maestroApiEnv)
            (MaestroApi.maestroSystemStart maestroApiEnv)
            (MaestroApi.maestroEraHistory maestroApiEnv)
            (MaestroApi.maestroGetSlotOfCurrentBlock maestroApiEnv)
        runProviders $ \gyLog' ->
          GYProviders
            { gyGetParameters = maestroGetParams
            , gySlotActions = maestroSlotActions
            , gyQueryUTxO = MaestroApi.maestroQueryUtxo maestroApiEnv
            , gyLookupDatum = MaestroApi.maestroLookupDatum maestroApiEnv
            , gySubmitTx = MaestroApi.maestroSubmitTx (Just True == turboSubmit) maestroApiEnv
            , gyAwaitTxConfirmed = MaestroApi.maestroAwaitTxConfirmed maestroApiEnv
            , gyGetStakeAddressInfo = MaestroApi.maestroStakeAddressInfo maestroApiEnv
            , gyGetGovState = MaestroApi.maestroGovState maestroApiEnv
            , gyGetDRepState = MaestroApi.maestroDRepState maestroApiEnv
            , gyGetDRepsState = MaestroApi.maestroDRepsState maestroApiEnv
            , gyGetStakePools = MaestroApi.maestroStakePools maestroApiEnv
            , gyGetConstitution = MaestroApi.maestroConstitution maestroApiEnv
            , gyGetProposals = MaestroApi.maestroProposals maestroApiEnv
            , gyGetMempoolTxs = MaestroApi.maestroMempoolTxs maestroApiEnv
            , gyLog'
            }
      GYBlockfrostCustom url mkey -> do
        let key = fromMaybe "" $ coerce mkey
            proj = Blockfrost.networkIdToProjectCustom url key
        blockfrostSlotActions <- makeSlotActions slotCachingTime $ Blockfrost.blockfrostGetSlotOfCurrentBlock proj
        blockfrostGetParams <-
          makeGetParameters
            (Blockfrost.blockfrostProtocolParams proj)
            (Blockfrost.blockfrostSystemStart proj)
            (Blockfrost.blockfrostEraHistory proj)
            (Blockfrost.blockfrostGetSlotOfCurrentBlock proj)
        runProviders $ \gyLog' ->
          GYProviders
            { gyGetParameters = blockfrostGetParams
            , gySlotActions = blockfrostSlotActions
            , gyQueryUTxO = Blockfrost.blockfrostQueryUtxo proj
            , gyLookupDatum = Blockfrost.blockfrostLookupDatum proj
            , gySubmitTx = Blockfrost.blockfrostSubmitTx proj
            , gyAwaitTxConfirmed = Blockfrost.blockfrostAwaitTxConfirmed proj
            , gyGetStakeAddressInfo = Blockfrost.blockfrostStakeAddressInfo proj
            , gyGetGovState = Blockfrost.blockfrostGovState proj
            , gyGetDRepState = Blockfrost.blockfrostDRepState proj
            , gyGetDRepsState = Blockfrost.blockfrostDRepsState proj
            , gyGetStakePools = Blockfrost.blockfrostStakePools proj
            , gyGetConstitution = Blockfrost.blockfrostConstitution proj
            , gyGetProposals = Blockfrost.blockfrostProposals proj
            , gyGetMempoolTxs = Blockfrost.blockfrostMempoolTxs proj
            , gyLog'
            }
      GYUtxoRpc cpiUtxoRpcHost cpiUtxoRpcPort cpiUtxoRpcUseTls cpiUtxoRpcRetry -> do
        -- cpiUtxoRpcRetry is Nothing => grapesy's own defaults (no reconnect,
        -- no timeout), matching prior behaviour. The integrator (whoever
        -- constructs GYUtxoRpc) decides the curve, not this module.
        let urconf = case cpiUtxoRpcRetry of
              Nothing -> UtxoRpcApi.defaultUtxoRpcConfig (Text.unpack cpiUtxoRpcHost) cpiUtxoRpcPort cpiUtxoRpcUseTls slotCachingTime
              Just GYUtxoRpcRetryConfig {urrcExponent, urrcDelayLoSec, urrcDelayHiSec, urrcDelayCapSec, urrcTimeoutSec, urrcKeepAlivePingIntervalSec, urrcIdleTimeoutSec} ->
                (UtxoRpcApi.defaultUtxoRpcConfig (Text.unpack cpiUtxoRpcHost) cpiUtxoRpcPort cpiUtxoRpcUseTls slotCachingTime)
                  { UtxoRpcApi.utxoRpcReconnectPolicy = cappedIndefiniteBackoff threadDelay urrcExponent (urrcDelayLoSec, urrcDelayHiSec) urrcDelayCapSec
                  , UtxoRpcApi.utxoRpcDefaultTimeout = Just (Timeout Second (TimeoutValue urrcTimeoutSec))
                  , UtxoRpcApi.utxoRpcKeepAlive = keepAliveSettings urrcKeepAlivePingIntervalSec urrcIdleTimeoutSec
                  }
        provider <- UtxoRpcApi.mkUtxoRpc urconf
        eraHistory <- utxoRpcNetworkEraHistory cfgNetworkId
        plutusV3CostModel <- utxoRpcNetworkPlutusV3CostModel cfgNetworkId

        UtxoRpcApi.withUtxoRpcConnection urconf $ \conn -> do
          gySlotActions <-
            UtxoRpcApi.utxoRpcSlotActions
              provider
              conn

          gyGetParameters <-
            UtxoRpcApi.utxoRpcGetParameters
              provider
              eraHistory
              plutusV3CostModel

          runProviders $ \gyLog' ->
            GYProviders
              { gyGetParameters
              , gySlotActions
              , gyQueryUTxO = UtxoRpcApi.utxoRpcQueryUtxo provider conn
              , gyLookupDatum = UtxoRpcApi.utxoRpcLookupDatum provider conn
              , gySubmitTx = UtxoRpcApi.utxoRpcSubmitTx provider conn
              , gyAwaitTxConfirmed = UtxoRpcApi.utxoRpcAwaitTxConfirmed provider conn
              , gyGetConstitution = UtxoRpcApi.utxoRpcGetConstitution provider
              , gyGetMempoolTxs = UtxoRpcApi.utxoRpcGetMempoolTxs provider conn
              , -- The fields that throw are not stubs pending implementation -- UTxO-RPC
                -- has no RPC for any of them. 'Certificate'/'DRep'/
                -- 'PoolRegistrationCert'/'GovernanceActionProposal' exist only as
                -- shapes embedded in a transaction body (what a tx *did*), never
                -- as queryable current ledger state. Reconstructing them would
                -- mean building and running a persistent chain-indexer on top of
                -- 'dumpHistory'/'watchTx', out of scope for a provider module;
                -- stake-address reward-account balance is a ledger-computed
                -- value that can't be reconstructed from on-chain events at all.
                -- Checked exhaustively against every Request/Response message in
                -- 'SyncService'/'QueryService'/'SubmitService'/'WatchService' --
                -- none of them return this state.
                gyGetStakeAddressInfo = \_ -> throwIO $ GYProviderUnsupportedOperation "UTxO-RPC" "stake address info: no RPC exposes reward-account state"
              , gyGetGovState = throwIO $ GYProviderUnsupportedOperation "UTxO-RPC" "governance state: no RPC exposes it"
              , gyGetDRepState = \_ -> throwIO $ GYProviderUnsupportedOperation "UTxO-RPC" "DRep state: no RPC exposes current DRep registry"
              , gyGetDRepsState = \_ -> throwIO $ GYProviderUnsupportedOperation "UTxO-RPC" "DRep states: no RPC exposes current DRep registry"
              , gyGetStakePools = throwIO $ GYProviderUnsupportedOperation "UTxO-RPC" "stake pools: no RPC exposes the pool registry"
              , gyGetProposals = \_ -> throwIO $ GYProviderUnsupportedOperation "UTxO-RPC" "governance proposals: no RPC exposes active proposals"
              , gyLog'
              }
   where
    runProviders mkProviders =
      bracket (mkLogEnv ns cfgLogging) closeScribes $ \logEnv -> do
        let gyLog' =
              GYLogConfiguration
                { cfgLogNamespace = mempty
                , cfgLogContexts = mempty
                , cfgLogDirector = Left logEnv
                }
            f' = if cfgLogTiming == Just True then f . logTiming else f

        e <- try $ f' $ adapt $ mkProviders gyLog'

        case e of
          Right a ->
            pure a
          Left (err :: SomeException) -> do
            logRun
              gyLog'
              GYError
              ((printf "ERROR: %s" $ show err) :: String)
            throwIO err

logTiming :: GYProviders -> GYProviders
logTiming providers@GYProviders {..} =
  GYProviders
    { gyLookupDatum = gyLookupDatum'
    , gySubmitTx = gySubmitTx'
    , gyAwaitTxConfirmed = gyAwaitTxConfirmed'
    , gySlotActions = gySlotActions'
    , gyGetParameters = gyGetParameters'
    , gyQueryUTxO = gyQueryUTxO'
    , gyGetStakeAddressInfo = gyGetStakeAddressInfo'
    , gyGetGovState = gyGetGovState'
    , gyGetDRepState = gyGetDRepState'
    , gyGetDRepsState = gyGetDRepsState'
    , gyLog' = gyLog'
    , gyGetStakePools = gyGetStakePools'
    , gyGetConstitution = gyGetConstitution'
    , gyGetProposals = gyGetProposals'
    , gyGetMempoolTxs = gyGetMempoolTxs'
    }
 where
  wrap :: String -> IO a -> IO a
  wrap msg m = do
    (!a, !t) <- duration m
    gyLog providers "" GYDebug $ msg <> " took " <> show t
    pure a

  gyLookupDatum' :: GYLookupDatum
  gyLookupDatum' = wrap "gyLookupDatum" . gyLookupDatum

  gySubmitTx' :: GYSubmitTx
  gySubmitTx' = wrap "gySubmitTx" . gySubmitTx

  gyAwaitTxConfirmed' :: GYAwaitTx
  gyAwaitTxConfirmed' p = wrap "gyAwaitTxConfirmed" . gyAwaitTxConfirmed p

  gySlotActions' :: GYSlotActions
  gySlotActions' =
    GYSlotActions
      { gyGetSlotOfCurrentBlock' = wrap "gyGetSlotOfCurrentBlock" $ gyGetSlotOfCurrentBlock providers
      , gyWaitForNextBlock' = wrap "gyWaitForNextBlock" $ gyWaitForNextBlock providers
      , gyWaitUntilSlot' = wrap "gyWaitUntilSlot" . gyWaitUntilSlot providers
      }

  gyGetParameters' :: GYGetParameters
  gyGetParameters' =
    GYGetParameters
      { gyGetProtocolParameters' = wrap "gyGetProtocolParameters" $ gyGetProtocolParameters providers
      , gyGetSystemStart' = wrap "gyGetSystemStart" $ gyGetSystemStart providers
      , gyGetEraHistory' = wrap "gyGetEraHistory" $ gyGetEraHistory providers
      , gyGetSlotConfig' = wrap "gyGetSlotConfig" $ gyGetSlotConfig providers
      }

  gyGetStakePools' = wrap "gyGetStakePools" gyGetStakePools

  gyQueryUTxO' :: GYQueryUTxO
  gyQueryUTxO' =
    GYQueryUTxO
      { gyQueryUtxosAtTxOutRefs' = wrap "gyQueryUtxosAtTxOutRefs" . gyQueryUtxosAtTxOutRefs providers
      , gyQueryUtxosAtTxOutRefsWithDatums' = case gyQueryUtxosAtTxOutRefsWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ wrap "gyQueryUtxosAtTxOutRefsWithDatums" . q
      , gyQueryUtxoAtTxOutRef' = wrap "gyQueryUtxoAtTxOutRef" . gyQueryUtxoAtTxOutRef providers
      , gyQueryUtxoRefsAtAddress' = wrap "gyQueryUtxoRefsAtAddress" . gyQueryUtxoRefsAtAddress providers
      , gyQueryUtxosAtAddress' = \addr mac -> wrap "gyQueryUtxosAtAddress'" $ gyQueryUtxosAtAddress providers addr mac
      , gyQueryUtxosWithAsset' = wrap "gyQueryUtxosWithAsset'" . gyQueryUtxosWithAsset providers
      , gyQueryUtxosAtAddressWithDatums' = case gyQueryUtxosAtAddressWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ \addr mac -> wrap "gyQueryUtxosAtAddressWithDatums'" $ q addr mac
      , gyQueryUtxosAtAddresses' = wrap "gyQueryUtxosAtAddresses" . gyQueryUtxosAtAddresses providers
      , gyQueryUtxosAtAddressesWithDatums' = case gyQueryUtxosAtAddressesWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ wrap "gyQueryUtxosAtAddressesWithDatums" . q
      , gyQueryUtxosAtPaymentCredential' = \cred -> wrap "gyQueryUtxosAtPaymentCredential" . gyQueryUtxosAtPaymentCredential providers cred
      , gyQueryUtxosAtPaymentCredWithDatums' = case gyQueryUtxosAtPaymentCredWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ \cred mac -> wrap "gyQueryUtxosAtPaymentCredWithDatums" $ q cred mac
      , gyQueryUtxosAtPaymentCredentials' = wrap "gyQueryUtxosAtPaymentCredentials" . gyQueryUtxosAtPaymentCredentials providers
      , gyQueryUtxosAtPaymentCredsWithDatums' = case gyQueryUtxosAtPaymentCredsWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ wrap "gyQueryUtxosAtPaymentCredsWithDatums" . q
      }

  gyGetStakeAddressInfo' :: GYStakeAddress -> IO (Maybe GYStakeAddressInfo)
  gyGetStakeAddressInfo' = wrap "gyGetStakeAddressInfo" . gyGetStakeAddressInfo

  gyGetGovState' :: IO (Maybe GYGovState)
  gyGetGovState' = wrap "gyGetGovState" gyGetGovState

  gyGetDRepState' :: GYCredential 'GYKeyRoleDRep -> IO (Maybe GYDRepState)
  gyGetDRepState' = wrap "gyGetDRepState" . gyGetDRepState

  gyGetDRepsState' :: Set (GYCredential 'GYKeyRoleDRep) -> IO (Map (GYCredential 'GYKeyRoleDRep) (Maybe GYDRepState))
  gyGetDRepsState' = wrap "gyGetDRepsState" . gyGetDRepsState

  gyGetConstitution' :: IO GYConstitution
  gyGetConstitution' = wrap "gyGetConstitution" gyGetConstitution

  gyGetProposals' :: Set GYGovActionId -> IO (Seq.Seq GYGovActionState)
  gyGetProposals' = wrap "gyGetProposals" . gyGetProposals

  gyGetMempoolTxs' = wrap "gyGetMempoolTxs" gyGetMempoolTxs

duration :: IO a -> IO (a, NominalDiffTime)
duration m = do
  start <- getCurrentTime
  a <- m
  end <- getCurrentTime
  pure (a, end `diffUTCTime` start)
