module GeniusYield.Providers.UtxoRpc (
  UtxoRpcConfig (..),
  defaultUtxoRpcConfig,
  exponentialBackoff,
  UtxoRpc,
  mkUtxoRpc,
  utxoRpcSlotActions,
  utxoRpcGetParameters,
  utxoRpcQueryUtxo,
  utxoRpcGetSlotOfCurrentBlock,
  utxoRpcLookupDatum,
  utxoRpcSubmitTx,
  utxoRpcAwaitTxConfirmed,
  utxoRpcGetMempoolTxs,
  utxoRpcGetConstitution,
  withUtxoRpcConnection,
  UtxoRpcConn,

  -- * Pure conversion helpers (exposed for unit testing)
  convertAddress,
  convertAddressToBytes,
  convertBigInt,
  convertMultiasset,
  convertAsset,
  convertTxOutputValue,
  convertTxOutRef,
  convertTxoRef,
  convertTxOutput,
  convertUtxoData,
  convertDatum,
  allPages,
  convertScript,
  convertNativeScript,
  convertNativeScriptList,
  convertScriptNOfK,
  convertPParams,
  convertEraHistory,
  systemStartFromGenesis,
  convertCostModels,
  convertPoolVotingThresholds,
  convertProtocolVersion,
  convertDRepVotingThresholds,
) where

import Cardano.Api qualified as Api
import Cardano.Slotting.Slot qualified as CSlot
import Cardano.Slotting.Time (SystemStart)
import Control.Lens ((?~))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Time (NominalDiffTime, UTCTime)

import GHC.Clock (getMonotonicTime)
import GeniusYield.Providers.Common (GYProviderException (..), parseEraHist)
import GeniusYield.Types
import Ouroboros.Consensus.Block (GenesisWindow (..))
import Ouroboros.Consensus.HardFork.History (Bound (..), EraEnd (..), EraParams (..), EraSummary (..), SafeZone (..), pattern NoPerasEnabled)

import Control.Concurrent (MVar, modifyMVarMasked_, newMVar, readMVar, threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO)
import Control.Concurrent.STM qualified as STM
import Control.Exception (SomeAsyncException, SomeException, catch, finally, fromException, handle, throwIO, try, tryJust)
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Network.GRPC.Client
import Network.GRPC.Client.StreamType.IO
import Network.GRPC.Common
import Network.GRPC.Common.Protobuf
import Network.HTTP2.Client (HTTP2Error (ConnectionIsClosed))

import Proto.Utxorpc.V1alpha.Cardano.Cardano_Fields qualified as Cardano_Fields
import Proto.Utxorpc.V1alpha.Query.Query
import Proto.Utxorpc.V1alpha.Query.Query_Fields (hash, index, keys, maybe'params, maybe'parsedState, maybe'txoRef, maybe'values, nativeBytes, values)

import Proto.Utxorpc.V1alpha.Cardano.Cardano (
  Asset,
  BigInt,
  BigInt'BigInt (..),
  Datum,
  Genesis,
  Multiasset,
  NativeScript,
  NativeScript'NativeScript (..),
  NativeScriptList,
  Script,
  Script'Script (..),
  ScriptNOfK,
  TxOutput,
 )
import Proto.Utxorpc.V1alpha.Cardano.Cardano_Fields (
  address,
  assets,
  coin,
  constitution,
  contentHash,
  k,
  maybe'anchor,
  maybe'bigInt,
  maybe'nativeScript,
  maybe'script,
  name,
  outputCoin,
  policyId,
  scripts,
  startTime,
  url,
 )
import Proto.Utxorpc.V1alpha.Sync.Sync
import Proto.Utxorpc.V1alpha.Sync.Sync_Fields qualified as Sync_Fields (maybe'tip, slot)

-- Imported qualified: 'Proto.Utxorpc.V1alpha.Query.Query' (open above) also
-- defines an unrelated 'AnyChainTx' (a fetched tx + its block reference), so
-- an open import here would make the type name ambiguous at every use site.
import Proto.Utxorpc.V1alpha.Submit.Submit qualified as ProtoSubmit
import Proto.Utxorpc.V1alpha.Submit.Submit_Fields qualified as Submit_Fields

import Cardano.Api.Ledger qualified as Api.L
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Api (referenceScriptTxOutL)
import Cardano.Ledger.Api qualified as Ledger (BabbageEra, BabbageEraTxOut, ConwayEra, DijkstraEra)
import Cardano.Ledger.BaseTypes (strictMaybeToMaybe)
import Cardano.Ledger.Binary qualified as CBOR (decodeFull')
import Cardano.Ledger.Conway.PParams (
  ConwayPParams (..),
  THKD (..),
 )
import Cardano.Ledger.Core (eraProtVerLow)
import Data.Ratio ((%))

import Proto.Utxorpc.V1alpha.Cardano.Cardano qualified as ProtoCardano

import Cardano.Ledger.Plutus qualified as LedgerPlutus
import Cardano.Slotting.Time qualified as CTime
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)

import Proto.Utxorpc.V1alpha.Query.Query_Fields qualified as Query_Fields

type instance RequestMetadata (Protobuf SyncService "readTip") = NoMetadata
type instance ResponseInitialMetadata (Protobuf SyncService "readTip") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf SyncService "readTip") = NoMetadata

type instance RequestMetadata (Protobuf QueryService "readUtxos") = NoMetadata
type instance ResponseInitialMetadata (Protobuf QueryService "readUtxos") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf QueryService "readUtxos") = NoMetadata

type instance RequestMetadata (Protobuf QueryService "readParams") = NoMetadata
type instance ResponseInitialMetadata (Protobuf QueryService "readParams") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf QueryService "readParams") = NoMetadata

type instance RequestMetadata (Protobuf QueryService "readGenesis") = NoMetadata
type instance ResponseInitialMetadata (Protobuf QueryService "readGenesis") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf QueryService "readGenesis") = NoMetadata

type instance RequestMetadata (Protobuf QueryService "readEraSummary") = NoMetadata
type instance ResponseInitialMetadata (Protobuf QueryService "readEraSummary") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf QueryService "readEraSummary") = NoMetadata

type instance RequestMetadata (Protobuf QueryService "searchUtxos") = NoMetadata
type instance ResponseInitialMetadata (Protobuf QueryService "searchUtxos") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf QueryService "searchUtxos") = NoMetadata

type instance RequestMetadata (Protobuf QueryService "readTx") = NoMetadata
type instance ResponseInitialMetadata (Protobuf QueryService "readTx") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf QueryService "readTx") = NoMetadata

type instance RequestMetadata (Protobuf QueryService "readData") = NoMetadata
type instance ResponseInitialMetadata (Protobuf QueryService "readData") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf QueryService "readData") = NoMetadata

type instance RequestMetadata (Protobuf ProtoSubmit.SubmitService "submitTx") = NoMetadata
type instance ResponseInitialMetadata (Protobuf ProtoSubmit.SubmitService "submitTx") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf ProtoSubmit.SubmitService "submitTx") = NoMetadata

type instance RequestMetadata (Protobuf ProtoSubmit.SubmitService "waitForTx") = NoMetadata
type instance ResponseInitialMetadata (Protobuf ProtoSubmit.SubmitService "waitForTx") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf ProtoSubmit.SubmitService "waitForTx") = NoMetadata

type instance RequestMetadata (Protobuf ProtoSubmit.SubmitService "readMempool") = NoMetadata
type instance ResponseInitialMetadata (Protobuf ProtoSubmit.SubmitService "readMempool") = NoMetadata
type instance ResponseTrailingMetadata (Protobuf ProtoSubmit.SubmitService "readMempool") = NoMetadata

-- | The server answered with something that we can not use.
throwInvalid :: String -> IO a
throwInvalid = throwIO . GYProviderInvalidResponse "UTxO-RPC" . Text.pack

utxoRpcGetSlotOfCurrentBlock :: Maybe Timeout -> UtxoRpcConn -> IO GYSlot
utxoRpcGetSlotOfCurrentBlock timeout uc = do
  response <-
    utxoRpcCallWithReconnect uc $ \conn ->
      nonStreaming
        conn
        (rpcWith @(Protobuf SyncService "readTip") def {callTimeout = timeout})
        (Proto (defMessage :: ReadTipRequest))

  case getProto response ^. Sync_Fields.maybe'tip of
    Nothing ->
      throwInvalid "ReadTipResponse did not contain a tip"
    Just blockRef ->
      pure $ slotFromWord64 (blockRef ^. Sync_Fields.slot)

--------------------------------------------------------------------------------
-- Configuration
--------------------------------------------------------------------------------

{- | A UTxO-RPC connection that can rebuild itself.

grapesy's own reconnect machinery ('connReconnectPolicy') does not notice
every connection that is lost, so 'utxoRpcCallWithReconnect' replaces the
connection when a call shows that it is of no more use:

* It died silently between calls. Keep-alive pings ('utxoRpcKeepAlive')
  catch that, but they are off by default. Without them, a call runs into
  its timeout: 'GrpcException' with 'GrpcDeadlineExceeded'.

* The server shut down gracefully, with a GOAWAY frame. Since http2 5.4.7,
  the client is then not stopped, but left to finish by itself, and
  grapesy's only finishes once we close the connection. So grapesy never
  reconnects, and every call fails with 'ConnectionIsClosed'.
-}
data UtxoRpcConn = UtxoRpcConn
  { ucCurrent :: !(MVar LiveConnection)
  , ucOpen :: !(Bool -> IO LiveConnection)
  -- ^ Opens another connection. Takes what 'lcConnected' is until the connection is ready or has failed.
  }

data LiveConnection = LiveConnection
  { lcConnection :: !Connection
  , lcConnected :: !(TVar Bool)
  {- ^ Our own view of connectivity, kept in sync via 'trackConnectivity'
  below hooking grapesy's public 'ReconnectPolicy'\/'onReconnect'\/
  'connOnConnection' callbacks. grapesy's 'Connection' is opaque and its
  internal readiness 'TVar' (@getConnectionToServer@,
  @Network.GRPC.Client.Connection@) is not part of the public API (it is
  @other-modules@ in grapesy's own @.cabal@), so we cannot read it
  directly -- this flag is the substitute, driven by the same disconnect
  events grapesy's own reconnect loop reacts to.

  Each connection has its own, so that one that we have replaced can not
  change the flag of its successor.
  -}
  }

{- | Run a UTxO-RPC call against the current connection, replacing the
connection if the call shows that it is lost, see 'UtxoRpcConn'.

Before dispatching, checks 'lcConnected'. If it is currently 'False' (a
disconnect has been observed and no reconnect has succeeded yet), fails
immediately with 'GrpcUnavailable' rather than dispatching at all --
dispatching would otherwise block indefinitely on grapesy's own
connection-acquisition wait, which is not bounded by 'callTimeout' (that
watchdog only starts once a connection has already been obtained).

If the flag is (or was) 'True', the call is raced against a watch on the
same flag: if a disconnect is detected /while/ the call is in flight
(including while it is still stuck acquiring a connection, from having
read the flag a moment before it flipped), the watch side wins and the
call is cancelled rather than left to hang. This closes the gap between
reading the flag and actually dispatching, which is otherwise a real
reappearance of the same unbounded wait for whichever caller lands in it.

__NOTE:__ the /failing/ call is not retried against the new connection.
Only the /next/ call benefits from it. This is a deliberate scope decision,
not an oversight: transparent retry would need every call site to be
safely re-driveable (submitTx in particular is not obviously safe to
silently retry), so it is left for a future pass if needed.

A failed flag check does /not/ replace the connection -- only a real
dispatched call does. A new connection has a fresh backoff schedule, so
replacing it from the flag check as well would mean every failing caller
during a sustained outage restarts that schedule, defeating
'cappedIndefiniteBackoff''s pacing. The background reconnect (driven by
whatever 'ReconnectPolicy' the caller configured) is already retrying on
its own regardless of any caller.
-}
utxoRpcCallWithReconnect :: UtxoRpcConn -> (Connection -> IO a) -> IO a
utxoRpcCallWithReconnect uc action = do
  live <- readMVar (ucCurrent uc)
  believedUp <- readTVarIO (lcConnected live)
  if not believedUp
    then throwGrpcError GrpcUnavailable
    else do
      outcome <-
        race
          ( atomically $ do
              v <- STM.readTVar (lcConnected live)
              if v then STM.retry else pure ()
          )
          (tryJust (\e -> if isLost e then Just e else Nothing) $ action $ lcConnection live)
      case outcome of
        Left () -> throwGrpcError GrpcUnavailable
        -- Not inside of the race, which could stop it halfway.
        Right (Left e) -> replaceConnection uc live >> throwIO e
        Right (Right a) -> pure a
 where
  isLost :: SomeException -> Bool
  isLost e
    | Just GrpcException {grpcError = GrpcDeadlineExceeded} <- fromException e = True
    | Just ConnectionIsClosed <- fromException e = True
    | otherwise = False

{- | Open a new connection in place of a lost one.

Does nothing if another call has already replaced it, so calls that fail
together open one connection and do not close each other's.

'lcConnected' of the new connection is 'False' until it is ready.
'openConnection' does not wait for that, so a call in the meantime would
otherwise fall through 'utxoRpcCallWithReconnect' straight into the
unbounded wait that the flag exists to prevent.

Neither opening nor closing waits for the server, so masking the whole
swap does not keep anyone from being stopped.
-}
replaceConnection :: UtxoRpcConn -> LiveConnection -> IO ()
replaceConnection uc lost =
  modifyMVarMasked_ (ucCurrent uc) $ \current ->
    if lcConnected current /= lcConnected lost
      then pure current
      else do
        new <- ucOpen uc False
        closeConnection $ lcConnection lost
        pure new

{- | Wrap a 'ReconnectPolicy' so its action clears 'flag' to 'False' as its
first step every time it runs. grapesy's own 'stayConnected' loop
(@Network.GRPC.Client.Run@) sets its internal readiness state to
\"not ready\" /before/ invoking the reconnect policy, so this always
observes a disconnect at least as promptly as grapesy's own internal
state does. Also threads a matching 'onReconnect' hook through every
subsequent policy in the chain, chaining any hook the wrapped policy
already supplied rather than discarding it.
-}
trackConnectivity :: TVar Bool -> ReconnectPolicy -> ReconnectPolicy
trackConnectivity flag (ReconnectPolicy act) = ReconnectPolicy $ do
  atomically $ STM.writeTVar flag False
  decision <- act
  pure $ case decision of
    DontReconnect -> DontReconnect
    DoReconnect r ->
      DoReconnect
        r
          { onReconnect = Just $ OnConnection $ do
              atomically $ STM.writeTVar flag True
              maybe (pure ()) runOnConnection (onReconnect r)
          , nextPolicy = trackConnectivity flag (nextPolicy r)
          }

withUtxoRpcConnection :: UtxoRpcConfig -> (UtxoRpcConn -> IO a) -> IO a
withUtxoRpcConnection config action = do
  -- Optimistic initial value: at this point 'openConnection' has not even
  -- been called yet, so there is no observed disconnect to justify 'False'.
  -- A call made before the first real state transition falls through to
  -- 'dispatch' and blocks on the real (bounded-by-the-race) acquisition,
  -- preserving "wait for ready" semantics for a healthy startup. If the
  -- initial connect genuinely fails, that failure runs the same wrapped
  -- reconnect-policy hook as any later disconnect (grapesy's own docs:
  -- "disconnected... or fail to establish a connection" are the same
  -- event), flipping this to 'False' and letting the race in
  -- 'utxoRpcCallWithReconnect' cancel the stuck first call instead of
  -- leaving it hanging.
  current <- open True >>= newMVar
  action UtxoRpcConn {ucCurrent = current, ucOpen = open} `finally` (readMVar current >>= closeConnection . lcConnection)
 where
  open initially = do
    connected <- newTVarIO initially
    connection <-
      openConnection
        connParams
          { connOnConnection = OnConnection $ do
              atomically $ STM.writeTVar connected True
              runOnConnection (connOnConnection connParams)
          , connReconnectPolicy = trackConnectivity connected (connReconnectPolicy connParams)
          }
        server
    pure LiveConnection {lcConnection = connection, lcConnected = connected}

  connParams =
    def
      { connReconnectPolicy = utxoRpcReconnectPolicy config
      , connDefaultTimeout = utxoRpcDefaultTimeout config
      , connHTTP2Settings = utxoRpcHTTP2Settings config
      , connKeepAlive = utxoRpcKeepAlive config
      }

  address' =
    Address
      (utxoRpcHost config)
      (fromIntegral $ utxoRpcPort config)
      Nothing

  server
    | utxoRpcUseTls config =
        ServerSecure
          (ValidateServer certStoreFromSystem)
          SslKeyLogNone
          address'
    | otherwise =
        ServerInsecure address'

{- | Configuration for an UTxO-RPC endpoint.

The endpoint is deliberately provider-neutral. Dolos is one possible
implementation of the UTxO-RPC server, but this provider targets the
UTxO-RPC protocol, not Dolos specifically.

The gRPC connection fields ('utxoRpcReconnectPolicy',
'utxoRpcDefaultTimeout', 'utxoRpcHTTP2Settings', 'utxoRpcKeepAlive') are required, not
defaulted, so callers must consciously decide them. Use
'defaultUtxoRpcConfig' to fall back to grapesy's own defaults (no
reconnect, no timeout, default HTTP/2 tuning, no keep-alive).
-}
data UtxoRpcConfig = UtxoRpcConfig
  { utxoRpcHost :: !String
  , utxoRpcPort :: !Int
  , utxoRpcUseTls :: !Bool
  , utxoRpcSlotCacheTime :: !NominalDiffTime
  , utxoRpcReconnectPolicy :: !ReconnectPolicy
  {- ^ Reconnect behaviour on a lost/failed connection. Use
  'exponentialBackoff' for retries, or build a custom 'ReconnectPolicy'
  via @grapesy@ (@Network.GRPC.Client@) directly -- not re-exported here.
  -}
  , utxoRpcDefaultTimeout :: !(Maybe Timeout)
  {- ^ Per-call timeout. 'Nothing' means calls can hang forever on a wedged
  connection, which also blocks 'utxoRpcReconnectPolicy' from ever
  triggering. Build a 'Timeout' via @grapesy@ directly.
  -}
  , utxoRpcHTTP2Settings :: !HTTP2Settings
  {- ^ HTTP/2 tuning (window sizes, @TCP_NODELAY@, frame rate limits).
  Build via @grapesy@ (@Network.GRPC.Common@) directly.
  -}
  , utxoRpcKeepAlive :: !(Maybe KeepAlive)
  {- ^ HTTP\/2 keep-alive pings. 'Nothing' disables them, so a connection
  that dies silently is only noticed when a call times out.
  -}
  }

{- | 'UtxoRpcConfig' with grapesy's defaults: no reconnect, no timeout,
default HTTP/2 tuning. Override via record update, e.g.:

> (defaultUtxoRpcConfig host port useTls slotCacheTime)
>   { utxoRpcReconnectPolicy = exponentialBackoff threadDelay 1.5 (0.5, 2.0) 10 }
-}
defaultUtxoRpcConfig :: String -> Int -> Bool -> NominalDiffTime -> UtxoRpcConfig
defaultUtxoRpcConfig host port useTls slotCacheTime =
  UtxoRpcConfig
    { utxoRpcHost = host
    , utxoRpcPort = port
    , utxoRpcUseTls = useTls
    , utxoRpcSlotCacheTime = slotCacheTime
    , utxoRpcReconnectPolicy = def
    , utxoRpcDefaultTimeout = Nothing
    , utxoRpcHTTP2Settings = def
    , utxoRpcKeepAlive = Nothing
    }

--------------------------------------------------------------------------------
-- Provider
--------------------------------------------------------------------------------

{- | Connection/client state for the UTxO-RPC provider.

The actual gRPC client is kept behind this type so the rest of Atlas does
not depend on the transport implementation.
-}
newtype UtxoRpc = UtxoRpc
  { utxoRpcConfig :: UtxoRpcConfig
  }

mkUtxoRpc :: UtxoRpcConfig -> IO UtxoRpc
mkUtxoRpc config =
  pure
    UtxoRpc
      { utxoRpcConfig = config
      }

--------------------------------------------------------------------------------
-- Genesis
--------------------------------------------------------------------------------

utxoRpcReadGenesis :: Maybe Timeout -> UtxoRpcConn -> IO Genesis
utxoRpcReadGenesis timeout uc = do
  response <-
    utxoRpcCallWithReconnect uc $ \conn ->
      nonStreaming
        conn
        (rpcWith @(Protobuf QueryService "readGenesis") def {callTimeout = timeout})
        (Proto (defMessage :: ReadGenesisRequest))

  case getProto response ^. Query_Fields.maybe'config of
    Nothing ->
      throwInvalid "ReadGenesisResponse has no config"
    Just (ReadGenesisResponse'Cardano genesis) ->
      pure genesis

--------------------------------------------------------------------------------
-- SystemStart
--------------------------------------------------------------------------------

utxoRpcSystemStart :: UtxoRpc -> IO SystemStart
utxoRpcSystemStart provider =
  withUtxoRpcConnection (utxoRpcConfig provider) $ \conn -> do
    genesis <- utxoRpcReadGenesis (utxoRpcDefaultTimeout $ utxoRpcConfig provider) conn
    either throwInvalid (pure . CTime.SystemStart) $ systemStartFromGenesis genesis

-- | The start in the Shelley genesis. The one in the Byron genesis has no fractions of a second, which the start of a private network can have.
systemStartFromGenesis :: Genesis -> Either String UTCTime
systemStartFromGenesis genesis = case genesis ^. Cardano_Fields.systemStart of
  ""
    | genesis ^. startTime == 0 -> Left "genesis has no start time"
    | otherwise -> Right $ posixSecondsToUTCTime $ fromIntegral $ genesis ^. startTime
  time -> case Aeson.fromJSON $ Aeson.String time of
    Aeson.Success start -> Right start
    Aeson.Error _ -> Left $ "genesis has the system_start " <> show time

--------------------------------------------------------------------------------
-- EraHistory
--------------------------------------------------------------------------------

-- | The era history that the server returns. Only for networks whose history we do not know, see 'GeniusYield.GYConfig'.
utxoRpcEraHistory :: UtxoRpc -> IO Api.EraHistory
utxoRpcEraHistory provider =
  withUtxoRpcConnection (utxoRpcConfig provider) $ \conn -> do
    genesis <- utxoRpcReadGenesis (utxoRpcDefaultTimeout $ utxoRpcConfig provider) conn
    response <-
      utxoRpcCallWithReconnect conn $ \c ->
        nonStreaming
          c
          (rpcWith @(Protobuf QueryService "readEraSummary") def {callTimeout = utxoRpcDefaultTimeout (utxoRpcConfig provider)})
          (Proto (defMessage :: ReadEraSummaryRequest))
    case getProto response ^. Query_Fields.maybe'summary of
      Nothing -> throwInvalid "ReadEraSummaryResponse has no summary"
      Just (ReadEraSummaryResponse'Cardano eras) ->
        either (throwInvalid . ("era history: " <>)) pure $ convertEraHistory genesis $ eras ^. Cardano_Fields.summaries

{- | Which eras a server lists, and what it calls them, differs. A private network often starts in a late era, and the ones before it are
missing. But the names do not matter for the conversion between slots, times and epochs, only the bounds and lengths do. So eras that
follow each other and have the same lengths become one here, and empty ones fill up the start.
-}
convertEraHistory :: Genesis -> [ProtoCardano.EraSummary] -> Either String Api.EraHistory
convertEraHistory genesis summaries = do
  activeSlots <- maybe (Left "genesis has no active_slots_coeff") (convertRational "active_slots_coeff") $ genesis ^. Cardano_Fields.maybe'activeSlotsCoeff
  unless (activeSlots > 0) $ Left "active_slots_coeff in genesis is not above 0"
  unless (genesis ^. Cardano_Fields.epochLength > 0) $ Left "genesis has no epoch_length"
  slotLength <- slotLengthInGenesis
  systemStart <- toRational . utcTimeToPOSIXSeconds <$> systemStartFromGenesis genesis
  listed <- traverse (maybe (Left "an era has no start") Right . (^. Cardano_Fields.maybe'start)) summaries
  firstStart <- maybe (Left "there are no eras") Right $ listToMaybe listed
  -- Servers round the start of the network, Dolos to seconds. So all times count from the start of the first era.
  let firstTime = toInteger $ firstStart ^. Cardano_Fields.time
      bound = boundFrom firstTime
      starts = bound <$> listed
  unless (firstStart ^. Cardano_Fields.slot == 0 && firstStart ^. Cardano_Fields.epoch == 0 && abs (firstTime % 1000 - systemStart) < 1) $
    Left "the first era does not start at slot 0 and the start time of genesis"
  let ends = fmap bound . (^. Cardano_Fields.maybe'end) <$> summaries
  unless (and $ zipWith (==) ends $ Just <$> drop 1 starts) $ Left "an era does not end where the next one starts"
  let
    -- Known as 3k/f
    window = ceiling $ 3 * toRational (genesis ^. Cardano_Fields.securityParam) / activeSlots
    era start end epochSize slotLength' =
      EraSummary
        { eraStart = start
        , eraEnd = end
        , eraParams =
            EraParams
              { eraEpochSize = CSlot.EpochSize epochSize
              , eraSlotLength = CTime.mkSlotLength slotLength'
              , eraSafeZone = StandardSafeZone window
              , eraGenesisWin = GenesisWindow window
              , eraPerasRoundLength = NoPerasEnabled
              }
        }
    -- The lengths of an era that is over follow from its bounds. Slots were never shorter than they are now, only longer in Byron. But Dingo
    -- leaves out the time of epochs without a block (seen in 0.104.0). Up to a second can be missing because of rounding.
    past (start, end)
      | start == end = Right Nothing
      | time <= fromInteger slots * toRational slotLength - 1 = Left "an era is shorter than its slots"
      | slots > 0 && epochs > 0 && time > 0 && slots `mod` epochs == 0 =
          Right $ Just $ era start (EraEnd end) (fromInteger $ slots `div` epochs) $ fromRational $ time / fromInteger slots
      | otherwise = Left "the bounds of an era do not fit together"
     where
      slots = toInteger (CSlot.unSlotNo $ boundSlot end) - toInteger (CSlot.unSlotNo $ boundSlot start)
      epochs = toInteger (CSlot.unEpochNo $ boundEpoch end) - toInteger (CSlot.unEpochNo $ boundEpoch start)
      time = toRational $ CTime.getRelativeTime (boundTime end) - CTime.getRelativeTime (boundTime start)
    current = era (last starts) EraUnbounded (fromIntegral $ genesis ^. Cardano_Fields.epochLength) slotLength
    join' e (next : later) | eraParams e == eraParams next = e {eraEnd = eraEnd next} : later
    join' e later = e : later
  eras <- foldr join' [] . (<> [current]) . catMaybes <$> traverse past (zip starts $ drop 1 starts)
  let start = eraStart $ head eras
      empty' = (head eras) {eraEnd = EraEnd start}
  maybe (Left "the lengths of slots or epochs changed too often") Right $ parseEraHist id $ replicate (7 - length eras) empty' <> eras
 where
  -- The time is an absolute one, in milliseconds.
  boundFrom firstTime b =
    Bound
      { boundTime = CTime.RelativeTime $ fromRational $ (toInteger (b ^. Cardano_Fields.time) - firstTime) % 1000
      , boundSlot = CSlot.SlotNo $ b ^. Cardano_Fields.slot
      , boundEpoch = CSlot.EpochNo $ b ^. Cardano_Fields.epoch
      , boundNextPerasRound = 0
      }

  -- UTxO-RPC does not say which unit this has. Dolos sends seconds and Dingo milliseconds. The longest slots that Cardano has had are the
  -- 20 seconds of Byron.
  slotLengthInGenesis = case genesis ^. Cardano_Fields.slotLength of
    0 -> Left "genesis has no slot_length"
    l
      | l <= 20 -> Right $ fromIntegral l
      | l >= 100 -> Right $ fromIntegral l / 1000
      | otherwise -> Left $ "slot_length " <> show l <> " in genesis could be seconds or milliseconds"

--------------------------------------------------------------------------------
-- Slot actions
--------------------------------------------------------------------------------

{- | Build Atlas' slot actions around the UTxO-RPC ReadTip operation.

The Grapesy connection is deliberately supplied by the caller.  Its
lifetime must cover the Atlas provider callback.
-}
utxoRpcSlotActions ::
  UtxoRpc ->
  UtxoRpcConn ->
  IO GYSlotActions
utxoRpcSlotActions provider conn =
  makeSlotActions
    (utxoRpcSlotCacheTime $ utxoRpcConfig provider)
    (utxoRpcGetSlotOfCurrentBlock (utxoRpcDefaultTimeout $ utxoRpcConfig provider) conn)

--------------------------------------------------------------------------------
-- Protocol parameters
--------------------------------------------------------------------------------

{- | Build Atlas' parameter provider around UTxO-RPC ReadParams.

Atlas caches system start and era history for the lifetime of the provider
and refreshes protocol parameters at epoch boundaries.

The caller supplies the era history and the cost model for Plutus V3 of a
network that has known ones, because Dolos does not return the right ones in
every version. With 'Nothing', they come from the server. See
'GeniusYield.GYConfig.utxoRpcNetworkEraHistory' and
'GeniusYield.GYConfig.utxoRpcNetworkPlutusV3CostModel'.
-}
utxoRpcGetParameters ::
  UtxoRpc ->
  Maybe Api.EraHistory ->
  Maybe [Integer] ->
  IO GYGetParameters
utxoRpcGetParameters provider eraHistory plutusV3CostModel =
  makeGetParameters
    (utxoRpcReadParams provider plutusV3CostModel)
    (utxoRpcSystemStart provider)
    (maybe (utxoRpcEraHistory provider) pure eraHistory)
    (withUtxoRpcConnection (utxoRpcConfig provider) (utxoRpcGetSlotOfCurrentBlock (utxoRpcDefaultTimeout $ utxoRpcConfig provider)))

utxoRpcReadParams :: UtxoRpc -> Maybe [Integer] -> IO ApiProtocolParameters
utxoRpcReadParams provider plutusV3CostModel =
  withUtxoRpcConnection
    (utxoRpcConfig provider)
    $ \conn -> do
      response <-
        utxoRpcCallWithReconnect conn $ \c ->
          nonStreaming
            c
            (rpcWith @(Protobuf QueryService "readParams") def {callTimeout = utxoRpcDefaultTimeout (utxoRpcConfig provider)})
            (Proto (defMessage :: ReadParamsRequest))

      let chainParams =
            getProto response ^. maybe'values

      case chainParams of
        Nothing ->
          throwInvalid "ReadParamsResponse has no values"
        Just chainParams' ->
          case chainParams' ^. maybe'params of
            Nothing ->
              throwInvalid "ReadParamsResponse values has no params"
            Just params ->
              case params of
                AnyChainParams'Cardano pparams ->
                  case convertPParams plutusV3CostModel pparams of
                    Left err ->
                      throwInvalid $
                        "protocol parameters conversion failed: "
                          <> err
                    Right result ->
                      pure result

convertPParams ::
  Maybe [Integer] ->
  ProtoCardano.PParams ->
  Either String ApiProtocolParameters
convertPParams plutusV3CostModel pparams = do
  minFeeA <-
    convertCoin
      "min_fee_coefficient"
      (pparams ^. Cardano_Fields.maybe'minFeeCoefficient)

  minFeeB <-
    convertCoin
      "min_fee_constant"
      (pparams ^. Cardano_Fields.maybe'minFeeConstant)

  keyDeposit <-
    convertCoin
      "stake_key_deposit"
      (pparams ^. Cardano_Fields.maybe'stakeKeyDeposit)

  poolDeposit <-
    convertCoin
      "pool_deposit"
      (pparams ^. Cardano_Fields.maybe'poolDeposit)

  minPoolCost <-
    convertCoin
      "min_pool_cost"
      (pparams ^. Cardano_Fields.maybe'minPoolCost)

  coinsPerUtxoByte <-
    convertCoin
      "coins_per_utxo_byte"
      (pparams ^. Cardano_Fields.maybe'coinsPerUtxoByte)

  protocolVersion <-
    convertProtocolVersion
      (pparams ^. Cardano_Fields.maybe'protocolVersion)

  poolInfluence <-
    convertBoundedRational @Ledger.NonNegativeInterval
      "pool_influence"
      (pparams ^. Cardano_Fields.maybe'poolInfluence)

  monetaryExpansion <-
    convertBoundedRational @Ledger.UnitInterval
      "monetary_expansion"
      (pparams ^. Cardano_Fields.maybe'monetaryExpansion)

  treasuryExpansion <-
    convertBoundedRational @Ledger.UnitInterval
      "treasury_expansion"
      (pparams ^. Cardano_Fields.maybe'treasuryExpansion)

  costModels <-
    convertCostModels
      plutusV3CostModel
      (pparams ^. Cardano_Fields.maybe'costModels)

  prices <-
    convertPrices
      (pparams ^. Cardano_Fields.maybe'prices)

  maxTxExUnits <-
    convertExUnits
      "max_execution_units_per_transaction"
      (pparams ^. Cardano_Fields.maybe'maxExecutionUnitsPerTransaction)

  maxBlockExUnits <-
    convertExUnits
      "max_execution_units_per_block"
      (pparams ^. Cardano_Fields.maybe'maxExecutionUnitsPerBlock)

  govActionDeposit <-
    convertCoin
      "governance_action_deposit"
      (pparams ^. Cardano_Fields.maybe'governanceActionDeposit)

  drepDeposit <-
    convertCoin
      "drep_deposit"
      (pparams ^. Cardano_Fields.maybe'drepDeposit)

  minFeeRefScriptCostPerByte <-
    convertBoundedRational @Ledger.NonNegativeInterval
      "min_fee_script_ref_cost_per_byte"
      (pparams ^. Cardano_Fields.maybe'minFeeScriptRefCostPerByte)

  poolVotingThresholds <-
    convertPoolVotingThresholds
      (pparams ^. Cardano_Fields.maybe'poolVotingThresholds)

  drepVotingThresholds <-
    convertDRepVotingThresholds
      (pparams ^. Cardano_Fields.maybe'drepVotingThresholds)

  pure $
    ConwayProtocolParameters $
      Ledger.PParams $
        ConwayPParams
          { cppTxFeePerByte =
              THKD $ Api.L.CoinPerByte minFeeA
          , cppTxFeeFixed =
              THKD minFeeB
          , cppMaxBBSize =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.maxBlockBodySize
          , cppMaxTxSize =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.maxTxSize
          , cppMaxBHSize =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.maxBlockHeaderSize
          , cppKeyDeposit =
              THKD keyDeposit
          , cppPoolDeposit =
              THKD poolDeposit
          , cppEMax =
              THKD $
                Ledger.EpochInterval $
                  fromIntegral $
                    pparams ^. Cardano_Fields.poolRetirementEpochBound
          , cppNOpt =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.desiredNumberOfPools
          , cppA0 =
              THKD poolInfluence
          , cppRho =
              THKD monetaryExpansion
          , cppTau =
              THKD treasuryExpansion
          , cppProtocolVersion =
              protocolVersion
          , cppMinPoolCost =
              THKD minPoolCost
          , cppCoinsPerUTxOByte =
              THKD $
                Api.L.CoinPerByte coinsPerUtxoByte
          , cppCostModels =
              THKD costModels
          , cppPrices =
              THKD prices
          , cppMaxTxExUnits =
              THKD maxTxExUnits
          , cppMaxBlockExUnits =
              THKD maxBlockExUnits
          , cppMaxValSize =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.maxValueSize
          , cppCollateralPercentage =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.collateralPercentage
          , cppMaxCollateralInputs =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.maxCollateralInputs
          , cppPoolVotingThresholds =
              THKD poolVotingThresholds
          , cppDRepVotingThresholds =
              THKD drepVotingThresholds
          , cppCommitteeMinSize =
              THKD $
                fromIntegral $
                  pparams ^. Cardano_Fields.minCommitteeSize
          , cppCommitteeMaxTermLength =
              THKD $
                Ledger.EpochInterval $
                  fromIntegral $
                    pparams ^. Cardano_Fields.committeeTermLimit
          , cppGovActionLifetime =
              THKD $
                Ledger.EpochInterval $
                  fromIntegral $
                    pparams ^. Cardano_Fields.governanceActionValidityPeriod
          , cppGovActionDeposit =
              THKD govActionDeposit
          , cppDRepDeposit =
              THKD drepDeposit
          , cppDRepActivity =
              THKD $
                Ledger.EpochInterval $
                  fromIntegral $
                    pparams ^. Cardano_Fields.drepInactivityPeriod
          , cppMinFeeRefScriptCostPerByte =
              THKD minFeeRefScriptCostPerByte
          }

convertCoin ::
  String ->
  Maybe ProtoCardano.BigInt ->
  Either String (Ledger.CompactForm Ledger.Coin)
convertCoin fieldName value = do
  amount <-
    convertBigIntField fieldName value

  maybe
    (Left $ "UTxO-RPC protocol parameter " <> fieldName <> " is negative or too large")
    Right
    (Ledger.toCompact $ Ledger.Coin amount)

convertBigIntField ::
  String ->
  Maybe ProtoCardano.BigInt ->
  Either String Integer
convertBigIntField fieldName value =
  case value of
    Nothing ->
      Left $
        "UTxO-RPC protocol parameter "
          <> fieldName
          <> " is missing"
    Just bigInt ->
      convertBigInt bigInt

convertProtocolVersion ::
  Maybe ProtoCardano.ProtocolVersion ->
  Either String Ledger.ProtVer
convertProtocolVersion value =
  case value of
    Nothing ->
      Left "UTxO-RPC protocol_version is missing"
    Just version -> do
      major <-
        maybe
          (Left "UTxO-RPC protocol_version major is out of bounds")
          Right
          (Ledger.mkVersion $ version ^. Cardano_Fields.major)

      pure $
        Ledger.ProtVer
          { Ledger.pvMajor = major
          , Ledger.pvMinor =
              fromIntegral $
                version ^. Cardano_Fields.minor
          }

convertRational ::
  String ->
  ProtoCardano.RationalNumber ->
  Either String Rational
convertRational fieldName value =
  let numerator =
        toInteger $
          value ^. Cardano_Fields.numerator

      denominator =
        toInteger $
          value ^. Cardano_Fields.denominator
   in if denominator == 0
        then
          Left $
            "UTxO-RPC protocol parameter "
              <> fieldName
              <> " has zero denominator"
        else
          pure $
            numerator % denominator

convertBoundedRational ::
  forall a.
  BoundedRational a =>
  String ->
  Maybe ProtoCardano.RationalNumber ->
  Either String a
convertBoundedRational fieldName value = do
  rational <-
    case value of
      Nothing ->
        Left $
          "UTxO-RPC protocol parameter "
            <> fieldName
            <> " is missing"
      Just value' ->
        convertRational fieldName value'

  maybe
    ( Left $
        "UTxO-RPC protocol parameter "
          <> fieldName
          <> " is outside its valid range"
    )
    Right
    (Ledger.boundRational @a rational)

-- 'VotingThresholds' is a flat 'repeated RationalNumber' in the utxorpc proto
-- (no named sub-fields at this call site) — index order is not documented in
-- the .proto, but matches how Dolos's grpc/v1alpha/query.rs constructs it
-- (github.com/txpipe/dolos, src/serve/grpc/v1alpha/query.rs).
convertPoolVotingThresholds ::
  Maybe ProtoCardano.VotingThresholds ->
  Either String Ledger.PoolVotingThresholds
convertPoolVotingThresholds Nothing =
  Left "UTxO-RPC protocol parameter pool_voting_thresholds is missing"
convertPoolVotingThresholds (Just vt) =
  case vt ^. Cardano_Fields.thresholds of
    [motionNoConfidence', committeeNormal', committeeNoConfidence', hardForkInitiation', ppSecurityGroup'] -> do
      motionNoConfidence <-
        convertBoundedRational @Ledger.UnitInterval
          "pool_voting_thresholds[0] (motion_no_confidence)"
          (Just motionNoConfidence')

      committeeNormal <-
        convertBoundedRational @Ledger.UnitInterval
          "pool_voting_thresholds[1] (committee_normal)"
          (Just committeeNormal')

      committeeNoConfidence <-
        convertBoundedRational @Ledger.UnitInterval
          "pool_voting_thresholds[2] (committee_no_confidence)"
          (Just committeeNoConfidence')

      hardForkInitiation <-
        convertBoundedRational @Ledger.UnitInterval
          "pool_voting_thresholds[3] (hard_fork_initiation)"
          (Just hardForkInitiation')

      ppSecurityGroup <-
        convertBoundedRational @Ledger.UnitInterval
          "pool_voting_thresholds[4] (pp_security_group)"
          (Just ppSecurityGroup')

      pure
        Ledger.PoolVotingThresholds
          { pvtPPSecurityGroup = ppSecurityGroup
          , pvtMotionNoConfidence = motionNoConfidence
          , pvtHardForkInitiation = hardForkInitiation
          , pvtCommitteeNormal = committeeNormal
          , pvtCommitteeNoConfidence = committeeNoConfidence
          }
    other ->
      Left $
        "UTxO-RPC protocol parameter pool_voting_thresholds has "
          <> show (length other)
          <> " values, expected 5"

convertDRepVotingThresholds ::
  Maybe ProtoCardano.VotingThresholds ->
  Either String Ledger.DRepVotingThresholds
convertDRepVotingThresholds Nothing =
  Left "UTxO-RPC protocol parameter drep_voting_thresholds is missing"
convertDRepVotingThresholds (Just vt) =
  case vt ^. Cardano_Fields.thresholds of
    [ motionNoConfidence'
      , committeeNormal'
      , committeeNoConfidence'
      , updateToConstitution'
      , hardForkInitiation'
      , ppNetworkGroup'
      , ppEconomicGroup'
      , ppTechnicalGroup'
      , ppGovGroup'
      , treasuryWithdrawal'
      ] -> do
        motionNoConfidence <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[0] (motion_no_confidence)"
            (Just motionNoConfidence')

        committeeNormal <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[1] (committee_normal)"
            (Just committeeNormal')

        committeeNoConfidence <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[2] (committee_no_confidence)"
            (Just committeeNoConfidence')

        updateToConstitution <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[3] (update_to_constitution)"
            (Just updateToConstitution')

        hardForkInitiation <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[4] (hard_fork_initiation)"
            (Just hardForkInitiation')

        ppNetworkGroup <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[5] (pp_network_group)"
            (Just ppNetworkGroup')

        ppEconomicGroup <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[6] (pp_economic_group)"
            (Just ppEconomicGroup')

        ppTechnicalGroup <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[7] (pp_technical_group)"
            (Just ppTechnicalGroup')

        ppGovGroup <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[8] (pp_gov_group)"
            (Just ppGovGroup')

        treasuryWithdrawal <-
          convertBoundedRational @Ledger.UnitInterval
            "drep_voting_thresholds[9] (treasury_withdrawal)"
            (Just treasuryWithdrawal')

        pure
          Ledger.DRepVotingThresholds
            { dvtUpdateToConstitution = updateToConstitution
            , dvtTreasuryWithdrawal = treasuryWithdrawal
            , dvtPPTechnicalGroup = ppTechnicalGroup
            , dvtPPNetworkGroup = ppNetworkGroup
            , dvtPPGovGroup = ppGovGroup
            , dvtPPEconomicGroup = ppEconomicGroup
            , dvtMotionNoConfidence = motionNoConfidence
            , dvtHardForkInitiation = hardForkInitiation
            , dvtCommitteeNormal = committeeNormal
            , dvtCommitteeNoConfidence = committeeNoConfidence
            }
    other ->
      Left $
        "UTxO-RPC protocol parameter drep_voting_thresholds has "
          <> show (length other)
          <> " values, expected 10"

convertExUnits ::
  String ->
  Maybe ProtoCardano.ExUnits ->
  Either String LedgerPlutus.OrdExUnits
convertExUnits fieldName value =
  case value of
    Nothing ->
      Left $
        "UTxO-RPC protocol parameter "
          <> fieldName
          <> " is missing"
    Just exUnits ->
      pure $
        LedgerPlutus.OrdExUnits $
          Ledger.ExUnits
            { Ledger.exUnitsSteps =
                fromIntegral $
                  exUnits ^. Cardano_Fields.steps
            , Ledger.exUnitsMem =
                fromIntegral $
                  exUnits ^. Cardano_Fields.memory
            }

convertPrices ::
  Maybe ProtoCardano.ExPrices ->
  Either String LedgerPlutus.Prices
convertPrices value =
  case value of
    Nothing ->
      Left "UTxO-RPC protocol parameter prices is missing"
    Just prices -> do
      steps <-
        convertBoundedRational @Ledger.NonNegativeInterval
          "prices.steps"
          (Just $ prices ^. Cardano_Fields.steps)

      memory <-
        convertBoundedRational @Ledger.NonNegativeInterval
          "prices.memory"
          (Just $ prices ^. Cardano_Fields.memory)

      pure $
        LedgerPlutus.Prices
          { Ledger.prSteps = steps
          , Ledger.prMem = memory
          }

{- | 'Maybe ProtoCardano.CostModels' -> the PlutusV1/V2 fields are still
sourced live from the response; PlutusV3 is overridden by the caller for some
networks (see 'utxoRpcGetParameters') since Dolos's derivation of it was wrong on
both its minibf and gRPC interfaces -- <https://github.com/txpipe/dolos/issues/1329 dolos#1329> for gRPC.
-}
convertCostModels ::
  Maybe [Integer] ->
  Maybe ProtoCardano.CostModels ->
  Either String LedgerPlutus.CostModels
convertCostModels plutusV3CostModel value =
  case value of
    Nothing ->
      Left "UTxO-RPC protocol parameter cost_models is missing"
    Just models -> do
      v1 <-
        requiredCostModel
          "plutus_v1"
          LedgerPlutus.PlutusV1
          (models ^. Cardano_Fields.maybe'plutusV1)

      v2 <-
        requiredCostModel
          "plutus_v2"
          LedgerPlutus.PlutusV2
          (models ^. Cardano_Fields.maybe'plutusV2)

      v3 <- case plutusV3CostModel of
        Just known ->
          first show $
            LedgerPlutus.mkCostModel
              LedgerPlutus.PlutusV3
              (fromIntegral <$> known)
        Nothing ->
          requiredCostModel
            "plutus_v3"
            LedgerPlutus.PlutusV3
            (models ^. Cardano_Fields.maybe'plutusV3)

      pure $
        LedgerPlutus.mkCostModels $
          Map.fromList
            [ (LedgerPlutus.PlutusV1, v1)
            , (LedgerPlutus.PlutusV2, v2)
            , (LedgerPlutus.PlutusV3, v3)
            ]

requiredCostModel ::
  String ->
  LedgerPlutus.Language ->
  Maybe ProtoCardano.CostModel ->
  Either String LedgerPlutus.CostModel
requiredCostModel fieldName language value =
  case value of
    Nothing ->
      Left $
        "UTxO-RPC protocol parameter "
          <> fieldName
          <> " is missing"
    Just model ->
      first show $
        LedgerPlutus.mkCostModel
          language
          (model ^. Cardano_Fields.values)

--------------------------------------------------------------------------------
-- UTxO queries
--------------------------------------------------------------------------------

{- | Atlas UTxO query implementation.

We intentionally provide only the non-datum operations for the MVP.

The *_WithDatums fields remain 'Nothing'.  Atlas' default implementations
would otherwise attempt to use gyLookupDatum, which is deliberately not
part of the initial UTxO-RPC provider.
-}
utxoRpcQueryUtxo :: UtxoRpc -> UtxoRpcConn -> GYQueryUTxO
utxoRpcQueryUtxo provider conn =
  GYQueryUTxO
    { gyQueryUtxosAtTxOutRefs' =
        utxoRpcReadUtxos provider conn
    , gyQueryUtxosAtTxOutRefsWithDatums' =
        Nothing
    , gyQueryUtxoAtTxOutRef' =
        utxoRpcReadUtxoAtTxOutRef provider conn
    , gyQueryUtxoRefsAtAddress' =
        \address' ->
          utxosRefs
            <$> utxoRpcQueryAddress provider conn address' Nothing
    , gyQueryUtxosAtAddress' =
        utxoRpcQueryAddress provider conn
    , gyQueryUtxosWithAsset' =
        utxoRpcQueryAsset provider conn
    , gyQueryUtxosAtAddressWithDatums' =
        Nothing
    , gyQueryUtxosAtAddresses' =
        foldMap (\address' -> utxoRpcQueryAddress provider conn address' Nothing)
    , gyQueryUtxosAtAddressesWithDatums' =
        Nothing
    , gyQueryUtxosAtPaymentCredential' =
        utxoRpcQueryPaymentCredential provider conn
    , gyQueryUtxosAtPaymentCredWithDatums' =
        Nothing
    , gyQueryUtxosAtPaymentCredentials' =
        foldMap (\credential -> utxoRpcQueryPaymentCredential provider conn credential Nothing)
    , gyQueryUtxosAtPaymentCredsWithDatums' =
        Nothing
    }

--------------------------------------------------------------------------------
-- ReadUtxos
--------------------------------------------------------------------------------

utxoRpcReadUtxos :: UtxoRpc -> UtxoRpcConn -> [GYTxOutRef] -> IO GYUTxOs
utxoRpcReadUtxos provider uc refs = do
  response <-
    utxoRpcCallWithReconnect uc $ \conn ->
      nonStreaming
        conn
        (rpcWith @(Protobuf QueryService "readUtxos") def {callTimeout = utxoRpcDefaultTimeout (utxoRpcConfig provider)})
        (Proto request)

  let responseItems =
        getProto response ^. Query_Fields.items

  case traverse convertUtxoData responseItems of
    Left err ->
      throwInvalid $ "readUtxos conversion failed: " <> err
    Right converted ->
      pure $ utxosFromList converted
 where
  request :: ReadUtxosRequest
  request =
    defMessage
      & keys
      .~ map convertTxOutRef refs

utxoRpcReadUtxoAtTxOutRef ::
  UtxoRpc ->
  UtxoRpcConn ->
  GYTxOutRef ->
  IO (Maybe GYUTxO)
utxoRpcReadUtxoAtTxOutRef provider conn ref = do
  utxos <- utxoRpcReadUtxos provider conn [ref]
  pure $
    case utxosToList utxos of
      [utxo] -> Just utxo
      _ -> Nothing

--------------------------------------------------------------------------------
-- Address conversion
--------------------------------------------------------------------------------

convertAddress :: ByteString -> Either String GYAddress
convertAddress bs = do
  addressAny <-
    first show $
      Api.deserialiseFromRawBytes
        Api.AsAddressAny
        bs

  pure $ addressFromApi addressAny

convertAddressToBytes :: GYAddress -> ByteString
convertAddressToBytes =
  Api.serialiseToRawBytes . addressToApi

--------------------------------------------------------------------------------
-- BigInt conversion
--------------------------------------------------------------------------------

convertBigInt :: BigInt -> Either String Integer
convertBigInt value =
  case value ^. maybe'bigInt of
    Nothing ->
      Left "UTxO-RPC BigInt has no value"
    Just bigInt ->
      case bigInt of
        BigInt'Int n ->
          pure $ fromIntegral n
        BigInt'BigUInt bytes ->
          pure $ bytesToInteger bytes
        BigInt'BigNInt bytes ->
          pure $ negate (bytesToInteger bytes)

bytesToInteger :: ByteString -> Integer
bytesToInteger =
  BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0

--------------------------------------------------------------------------------
-- Native asset conversion
--------------------------------------------------------------------------------

convertMultiasset ::
  Multiasset ->
  Either String [(GYAssetClass, Integer)]
convertMultiasset multiasset = do
  let policyIdBytes = multiasset ^. policyId

  policyId' <-
    first show $
      Api.deserialiseFromRawBytes
        Api.AsPolicyId
        policyIdBytes

  let mintingPolicyId' = mintingPolicyIdFromApi policyId'

  traverse
    (convertAsset mintingPolicyId')
    (multiasset ^. assets)

convertAsset ::
  GYMintingPolicyId ->
  Asset ->
  Either String (GYAssetClass, Integer)
convertAsset mintingPolicyId' asset = do
  quantity <-
    convertBigInt (asset ^. outputCoin)

  tokenName <-
    maybe
      (Left "UTxO-RPC token name exceeds 32 bytes")
      Right
      (tokenNameFromBS (asset ^. name))

  pure
    ( GYToken mintingPolicyId' tokenName
    , quantity
    )

--------------------------------------------------------------------------------
-- Value conversion
--------------------------------------------------------------------------------

convertTxOutputValue ::
  TxOutput ->
  Either String GYValue
convertTxOutputValue txOutput = do
  lovelace <- convertBigInt (txOutput ^. coin)

  nativeAssets <-
    concat
      <$> traverse
        convertMultiasset
        (txOutput ^. assets)

  pure $
    valueFromList
      ( (GYLovelace, lovelace)
          : nativeAssets
      )

--------------------------------------------------------------------------------
-- TxOutRef conversion
--------------------------------------------------------------------------------

convertTxOutRef :: GYTxOutRef -> TxoRef
convertTxOutRef ref =
  let Api.TxIn txId (Api.TxIx ix) = txOutRefToApi ref
   in defMessage
        & hash
        .~ Api.serialiseToRawBytes txId
        & index
        .~ fromIntegral ix

convertTxoRef :: TxoRef -> Either String GYTxOutRef
convertTxoRef ref = do
  txId <-
    first show $
      Api.deserialiseFromRawBytes
        Api.AsTxId
        (ref ^. hash)

  ix <- maybe (Left "UTxO-RPC output index is too large") Right $ integralToApiIx (ref ^. index)

  pure $ txOutRefFromApiTxIdIx txId ix

--------------------------------------------------------------------------------
-- TxOutput conversion
--------------------------------------------------------------------------------

convertTxOutput ::
  GYTxOutRef ->
  TxOutput ->
  Either String GYUTxO
convertTxOutput ref txOutput = do
  address' <- convertAddress (txOutput ^. address)

  value <- convertTxOutputValue txOutput

  outDatum <-
    maybe
      (Right GYOutDatumNone)
      convertDatum
      (txOutput ^. Cardano_Fields.maybe'datum)

  refScript <-
    maybe
      (Right Nothing)
      (fmap Just . convertScript)
      (txOutput ^. maybe'script)

  pure $
    GYUTxO
      { utxoRef = ref
      , utxoAddress = address'
      , utxoValue = value
      , utxoOutDatum = outDatum
      , utxoRefScript = refScript
      }

{- | A UTxO of a response.

The parsed output does not say everything, so this reads some of it from the bytes of the output, if the server sends them:

* UTxO-RPC v1alpha has no field for the guards of simple scripts.

* Dolos adds the datum to an output that only has its hash, if it knows the datum. The answer then looks the same as for an inline datum.
-}
convertUtxoData :: AnyUtxoData -> Either String GYUTxO
convertUtxoData item = do
  txoRef <- maybe (Left "UTxO-RPC item has no txo_ref") Right (item ^. maybe'txoRef)
  ref <- convertTxoRef txoRef
  parsedState <- maybe (Left "UTxO-RPC item has no parsed_state") Right (item ^. maybe'parsedState)
  case parsedState of
    AnyUtxoData'Cardano txOutput -> case detailsFromOutput (item ^. nativeBytes) of
      Left err
        | Just (Script'Native _) <- txOutput ^. maybe'script >>= (^. Cardano_Fields.maybe'script)
        , not $ BS.null (item ^. nativeBytes) ->
            Left $ "UTxO-RPC item has bytes that can not be read: " <> show err
        | otherwise -> convertTxOutput ref txOutput
      Right OutputDetails {..} -> do
        utxo <- convertTxOutput ref $ if isJust odSimpleScript then txOutput & maybe'script .~ Nothing else txOutput
        pure
          utxo
            { utxoRefScript = maybe (utxoRefScript utxo) (Just . GYSimpleScript) odSimpleScript
            , utxoOutDatum = maybe (utxoOutDatum utxo) GYOutDatumHash odDatumHash
            }

-- | What we read from the bytes of an output.
data OutputDetails = OutputDetails
  { odSimpleScript :: !(Maybe GYSimpleScript)
  -- ^ The reference script, if it is a simple one.
  , odDatumHash :: !(Maybe GYDatumHash)
  -- ^ The hash of the datum, if the output has only that.
  }

{- | Reads the bytes of an output. The Dijkstra era also reads most outputs of earlier eras, but not all that are on the chain: it rejects
an amount with an empty map of tokens, which Conway accepts, and Conway rejects one with zero tokens, which was possible before.
Anyone can send such an output to any address, so failing for one would block the lookups of that address.
-}
detailsFromOutput :: ByteString -> Either Api.DecoderError OutputDetails
detailsFromOutput bytes =
  decodeAs Api.ShelleyBasedEraDijkstra (eraProtVerLow @Ledger.DijkstraEra)
    `orElse` decodeAs Api.ShelleyBasedEraConway (eraProtVerLow @Ledger.ConwayEra)
    `orElse` decodeAs Api.ShelleyBasedEraConway (eraProtVerLow @Ledger.BabbageEra)
 where
  -- The error of the first one says most.
  orElse (Left err) other = first (const err) other
  orElse result _ = result

  decodeAs :: Ledger.BabbageEraTxOut (Api.ShelleyLedgerEra era) => Api.ShelleyBasedEra era -> Ledger.Version -> Either Api.DecoderError OutputDetails
  decodeAs era version = details era <$> CBOR.decodeFull' version bytes

  details :: Ledger.BabbageEraTxOut (Api.ShelleyLedgerEra era) => Api.ShelleyBasedEra era -> Ledger.TxOut (Api.ShelleyLedgerEra era) -> OutputDetails
  details era out =
    OutputDetails
      { odSimpleScript = do
          script <- strictMaybeToMaybe $ out ^. referenceScriptTxOutL
          GYSimpleScript simple <- someScriptFromReferenceApi $ Api.scriptInEraToRefScript $ Api.fromShelleyBasedScript era script
          pure simple
      , odDatumHash = case out ^. Ledger.datumTxOutF of
          LedgerPlutus.DatumHash h -> Just $ datumHashFromApi $ Api.ScriptDataHash h
          _noHash -> Nothing
      }

--------------------------------------------------------------------------------
-- Datum conversion
--------------------------------------------------------------------------------

convertDatum :: Datum -> Either String GYOutDatum
convertDatum datum =
  case datum ^. Cardano_Fields.maybe'payload of
    Nothing
      | BS.null (datum ^. Cardano_Fields.hash) ->
          -- Dolos always emits a Datum submessage, even for outputs with no
          -- datum at all (pallas-utxorpc's map_tx_datum sets hash=[], payload=None
          -- in that case). Empty hash + no payload means "no datum", not a genuine
          -- hash-only datum (a real hash is always 32 bytes) -- see TODO.md for the
          -- upstream Dolos fix to stop emitting this degenerate message.
          pure GYOutDatumNone
      | otherwise -> do
          datumHash <-
            first
              (\err -> "UTxO-RPC datum hash decode failed: " <> show err)
              ( Api.deserialiseFromRawBytes
                  (Api.AsHash Api.AsScriptData)
                  (datum ^. Cardano_Fields.hash)
              )

          pure $ GYOutDatumHash (datumHashFromApi datumHash)
    Just _payload -> do
      hashableScriptData <-
        first
          (\err -> "UTxO-RPC datum CBOR decode failed: " <> show err)
          ( Api.deserialiseFromCBOR
              Api.AsHashableScriptData
              (datum ^. Cardano_Fields.originalCbor)
          )

      pure $
        GYOutDatumInline $
          datumFromApi' hashableScriptData

--------------------------------------------------------------------------------
-- Script conversion
--------------------------------------------------------------------------------

convertScript :: Script -> Either String GYAnyScript
convertScript script = do
  script' <-
    maybe
      (Left "UTxO-RPC script has no script value")
      Right
      (script ^. maybe'script)

  case script' of
    Script'PlutusV1 bytes ->
      pure $
        GYPlutusScript $
          scriptFromSerialisedScript @'PlutusV1 $
            SBS.toShort bytes
    Script'PlutusV2 bytes ->
      pure $
        GYPlutusScript $
          scriptFromSerialisedScript @'PlutusV2 $
            SBS.toShort bytes
    Script'PlutusV3 bytes ->
      pure $
        GYPlutusScript $
          scriptFromSerialisedScript @'PlutusV3 $
            SBS.toShort bytes
    Script'PlutusV4 bytes ->
      pure $
        GYPlutusScript $
          scriptFromSerialisedScript @'PlutusV4 $
            SBS.toShort bytes
    Script'Native nativeScript ->
      GYSimpleScript <$> convertNativeScript nativeScript

convertNativeScript :: NativeScript -> Either String GYSimpleScript
convertNativeScript nativeScript = do
  nativeScript' <-
    maybe
      (Left "UTxO-RPC native script has no native_script value. It may have a guard, which UTxO-RPC v1alpha does not know, and the server did not send the bytes of the output")
      Right
      (nativeScript ^. maybe'nativeScript)

  case nativeScript' of
    NativeScript'ScriptPubkey bytes -> do
      keyHash <-
        first
          show
          (Api.deserialiseFromRawBytes (Api.AsHash Api.AsPaymentKey) bytes)

      pure $ RequireSignature $ paymentKeyHashFromApi keyHash
    NativeScript'ScriptAll scriptList ->
      RequireAllOf <$> convertNativeScriptList scriptList
    NativeScript'ScriptAny scriptList ->
      RequireAnyOf <$> convertNativeScriptList scriptList
    NativeScript'ScriptNOfK scriptNOfK ->
      convertScriptNOfK scriptNOfK
    NativeScript'InvalidBefore slot' ->
      pure $ RequireTimeAfter (slotFromWord64 slot')
    NativeScript'InvalidHereafter slot' ->
      pure $ RequireTimeBefore (slotFromWord64 slot')

convertNativeScriptList :: NativeScriptList -> Either String [GYSimpleScript]
convertNativeScriptList scriptList =
  traverse convertNativeScript (scriptList ^. Cardano_Fields.items)

convertScriptNOfK :: ScriptNOfK -> Either String GYSimpleScript
convertScriptNOfK scriptNOfK =
  RequireMOf
    (fromIntegral $ scriptNOfK ^. k)
    <$> traverse
      convertNativeScript
      (scriptNOfK ^. scripts)

--------------------------------------------------------------------------------
-- SearchUtxos
--------------------------------------------------------------------------------

{- | Gets every page of a search. Takes a function that gets the page for a token and returns the token of the next page.
The first page has an empty token, and so has what comes after the last one.
-}
allPages :: (Text -> IO ([a], Text)) -> IO [a]
allPages getPage = go mempty mempty
 where
  go seen token = do
    (page, next) <- getPage token
    let seen' = Set.insert token seen
    if Text.null next
      then pure page
      else do
        when (next `Set.member` seen') $ throwInvalid $ "searchUtxos returned the page token " <> show next <> " twice"
        (page <>) <$> go seen' next

utxoRpcSearchUtxos ::
  UtxoRpc ->
  UtxoRpcConn ->
  ProtoCardano.TxOutputPattern ->
  IO GYUTxOs
utxoRpcSearchUtxos provider uc pattern' = do
  responseItems <- allPages $ \token -> do
    response <-
      utxoRpcCallWithReconnect uc $ \conn ->
        nonStreaming
          conn
          (rpcWith @(Protobuf QueryService "searchUtxos") def {callTimeout = utxoRpcDefaultTimeout (utxoRpcConfig provider)})
          (Proto $ request & Query_Fields.startToken .~ token)
    pure (getProto response ^. Query_Fields.items, getProto response ^. Query_Fields.nextToken)

  case traverse convertUtxoData responseItems of
    Left err ->
      throwInvalid $
        "searchUtxos conversion failed: "
          <> err
    Right converted ->
      pure $ utxosFromList converted
 where
  request :: SearchUtxosRequest
  request =
    defMessage
      & Query_Fields.maybe'predicate
      ?~ ( defMessage
             & Query_Fields.maybe'match
             ?~ ( defMessage
                    & Query_Fields.maybe'utxoPattern
                    ?~ AnyUtxoPattern'Cardano pattern'
                )
         )

utxoRpcQueryAddress ::
  UtxoRpc ->
  UtxoRpcConn ->
  GYAddress ->
  Maybe GYAssetClass ->
  IO GYUTxOs
utxoRpcQueryAddress provider conn address' assetClass = do
  pattern' <-
    case assetClass of
      Nothing ->
        pure $
          defMessage
            & Cardano_Fields.maybe'address
            ?~ ( defMessage
                   & Cardano_Fields.exactAddress
                   .~ convertAddressToBytes address'
               )
      Just assetClass' ->
        pure $
          defMessage
            & Cardano_Fields.maybe'address
            ?~ ( defMessage
                   & Cardano_Fields.exactAddress
                   .~ convertAddressToBytes address'
               )
              & Cardano_Fields.maybe'asset
              .~ convertAssetPattern assetClass'

  utxoRpcSearchUtxos provider conn pattern'

utxoRpcQueryAsset :: UtxoRpc -> UtxoRpcConn -> GYNonAdaToken -> IO GYUTxOs
utxoRpcQueryAsset provider conn (GYNonAdaToken policyId' tokenName) =
  utxoRpcSearchUtxos
    provider
    conn
    ( defMessage
        & Cardano_Fields.maybe'asset
        ?~ ( defMessage
               & Cardano_Fields.policyId
               .~ Api.serialiseToRawBytes (mintingPolicyIdToApi policyId')
               & Cardano_Fields.assetName
               .~ Api.serialiseToRawBytes (tokenNameToApi tokenName)
           )
    )

utxoRpcQueryPaymentCredential ::
  UtxoRpc ->
  UtxoRpcConn ->
  GYPaymentCredential ->
  Maybe GYAssetClass ->
  IO GYUTxOs
utxoRpcQueryPaymentCredential provider conn credential assetClass = do
  paymentPart' <-
    case convertPaymentCredential credential of
      Left err ->
        throwInvalid err
      Right value ->
        pure value

  let addressPattern =
        defMessage
          & Cardano_Fields.paymentPart
          .~ paymentPart'

      pattern' =
        case assetClass of
          Nothing ->
            defMessage
              & Cardano_Fields.maybe'address
              ?~ addressPattern
          Just assetClass' ->
            defMessage
              & Cardano_Fields.maybe'address
              ?~ addressPattern
                & Cardano_Fields.maybe'asset
                .~ convertAssetPattern assetClass'

  utxoRpcSearchUtxos provider conn pattern'

-- | 'Nothing' for ada: every UTxO has some, so there is nothing to filter by.
convertAssetPattern ::
  GYAssetClass ->
  Maybe ProtoCardano.AssetPattern
convertAssetPattern assetClass =
  case assetClass of
    GYLovelace ->
      Nothing
    GYToken policyId' tokenName ->
      Just $
        defMessage
          & Cardano_Fields.policyId
          .~ Api.serialiseToRawBytes
            (mintingPolicyIdToApi policyId')
          & Cardano_Fields.assetName
          .~ Api.serialiseToRawBytes
            (tokenNameToApi tokenName)

convertPaymentCredential ::
  GYPaymentCredential ->
  Either String ByteString
convertPaymentCredential credential =
  case credential of
    GYPaymentCredentialByKey keyHash ->
      pure $
        Api.serialiseToRawBytes
          (paymentKeyHashToApi keyHash)
    GYPaymentCredentialByScript scriptHash' ->
      pure $
        Api.serialiseToRawBytes
          (scriptHashToApi scriptHash')

--------------------------------------------------------------------------------
-- Datum lookup
--------------------------------------------------------------------------------

-- | Look up a datum by its hash via UTxO-RPC's ReadData.
utxoRpcLookupDatum :: UtxoRpc -> UtxoRpcConn -> GYLookupDatum
utxoRpcLookupDatum provider uc dh = do
  response <-
    utxoRpcCallWithReconnect uc $ \conn ->
      nonStreaming
        conn
        (rpcWith @(Protobuf QueryService "readData") def {callTimeout = utxoRpcDefaultTimeout (utxoRpcConfig provider)})
        (Proto request)

  case getProto response ^. values of
    [] ->
      pure Nothing
    item : _ ->
      case convertAnyChainDatum item of
        Left err ->
          throwInvalid $ "readData conversion failed: " <> err
        Right d ->
          pure $ Just d
 where
  request :: ReadDataRequest
  request =
    defMessage
      & keys
      .~ [Api.serialiseToRawBytes (datumHashToApi dh)]

  convertAnyChainDatum :: AnyChainDatum -> Either String GYDatum
  convertAnyChainDatum item =
    first
      (\err -> "UTxO-RPC datum CBOR decode failed: " <> show err)
      (datumFromApi' <$> Api.deserialiseFromCBOR Api.AsHashableScriptData (item ^. nativeBytes))

--------------------------------------------------------------------------------
-- Submit tx
--------------------------------------------------------------------------------

-- | Submit a signed 'GYTx' via UTxO-RPC's SubmitTx.
utxoRpcSubmitTx :: UtxoRpc -> UtxoRpcConn -> GYSubmitTx
utxoRpcSubmitTx provider uc tx = do
  response <-
    utxoRpcCallWithReconnect uc $ \conn ->
      nonStreaming
        conn
        (rpcWith @(Protobuf ProtoSubmit.SubmitService "submitTx") def {callTimeout = utxoRpcDefaultTimeout (utxoRpcConfig provider)})
        (Proto request)

  either
    (\err -> throwInvalid $ "submitTx returned an unparseable tx id: " <> err)
    pure
    (first show $ Api.deserialiseFromRawBytes Api.AsTxId (getProto response ^. Submit_Fields.ref))
    <&> txIdFromApi
 where
  request :: ProtoSubmit.SubmitTxRequest
  request =
    defMessage
      & Submit_Fields.tx
      .~ ( defMessage
             & Submit_Fields.raw
             .~ txToCBOR tx
         )

--------------------------------------------------------------------------------
-- Await tx confirmation
--------------------------------------------------------------------------------

{- | Await confirmation of a 'GYTxId', for 'maxAttempts' times 'checkInterval' in total.

UTxO-RPC's WaitForTx reports each stage of the transaction on a stream. A server such as Dolos only knows the stages of the
transactions in its own mempool, so it says nothing about one that was submitted elsewhere, or that was confirmed long ago. So each
round first asks with ReadTx whether the transaction is on chain, and then follows the stream for a few seconds.

__NOTE:__ UTxO-RPC's 'WaitForTxResponse' only reports a coarse-grained
'Stage' (acknowledged\/mempool\/network\/confirmed), not a block-depth
confirmation count. This provider treats 'STAGE_CONFIRMED' as satisfying
any requested 'confirmations' depth -- there is no way to distinguish "1
confirmation" from "N confirmations" over UTxO-RPC as it stands.
-}
utxoRpcAwaitTxConfirmed :: UtxoRpc -> UtxoRpcConn -> GYAwaitTx
utxoRpcAwaitTxConfirmed _provider uc params@GYAwaitTxParameters {..} txId = do
  start <- getMonotonicTime
  let end = start + fromIntegral maxAttempts * fromIntegral checkInterval / 1_000_000
      go = do
        now <- getMonotonicTime
        when (now >= end) $ throwIO $ GYAwaitTxException params
        let seconds = min (end - now) $ max 5 $ fromIntegral checkInterval / 1_000_000
            isConfirmed conn =
              try (isOnChain seconds conn) >>= \case
                Right True -> pure True
                Right False -> waitFor seconds conn
                -- The server may only be slow to look up transactions. If the stream brings nothing either, the connection may be dead, and
                -- this error has it replaced.
                Left e -> waitFor seconds conn >>= \confirmed -> if confirmed then pure True else throwIO (e :: GrpcException)
        confirmed <- utxoRpcCallWithReconnect uc isConfirmed `catch` \e -> if isInterruption e then pure False else throwIO e
        unless confirmed $ threadDelay checkInterval >> go
  go
 where
  request :: ProtoSubmit.WaitForTxRequest
  request =
    defMessage
      & Submit_Fields.ref
      .~ [Api.serialiseToRawBytes (txIdToApi txId)]

  -- Whether the server has the transaction in a block. Throws if there is no answer. If the server refuses to say, there is still the
  -- stream.
  isOnChain :: Double -> Connection -> IO Bool
  isOnChain seconds conn =
    handle (\e -> if meansNoAnswer e then throwIO e else pure False) $ do
      response <-
        nonStreaming
          conn
          (rpcWith @(Protobuf QueryService "readTx") def {callTimeout = Just $ milliseconds seconds})
          (Proto $ defMessage & Query_Fields.hash .~ Api.serialiseToRawBytes (txIdToApi txId))
      pure $ isJust $ getProto response ^. Query_Fields.maybe'tx

  milliseconds :: Double -> Timeout
  milliseconds seconds = Timeout Millisecond $ TimeoutValue $ min 99_999_999 $ ceiling $ seconds * 1_000

  -- Whether the server says that the transaction is confirmed, before the stream ends and within these seconds.
  waitFor :: Double -> Connection -> IO Bool
  waitFor seconds conn =
    -- Without a timeout here, the server would get the one for all other calls. When this one is over, the connection is still good.
    handle (\e -> if grpcError e == GrpcDeadlineExceeded then pure False else throwIO e)
      $ withRPC
        conn
        def {callTimeout = Just $ milliseconds seconds}
        (Proxy @(Protobuf ProtoSubmit.SubmitService "waitForTx"))
      $ \call -> do
        -- We leave once the transaction is confirmed, although the server may have more to say.
        expectCancellation call
        sendFinalInput call $ Proto request
        let untilConfirmed =
              recvOutput call >>= \case
                StreamElem response | saysConfirmed response -> pure True
                StreamElem _ -> untilConfirmed
                FinalElem response _ -> pure $ saysConfirmed response
                NoMoreElems _ -> pure False
            saysConfirmed response = getProto response ^. Submit_Fields.stage == ProtoSubmit.STAGE_CONFIRMED
        untilConfirmed

  -- The connection broke, or may have. Other answers of the server, such as that it does not know the method, stay the same if we ask again.
  isInterruption :: SomeException -> Bool
  isInterruption e
    | Just (_ :: SomeAsyncException) <- fromException e = False
    | Just e' <- fromException e = meansNoAnswer e'
    | otherwise = True

  meansNoAnswer :: GrpcException -> Bool
  meansNoAnswer e = grpcError e `elem` [GrpcUnavailable, GrpcDeadlineExceeded]

--------------------------------------------------------------------------------
-- Mempool
--------------------------------------------------------------------------------

{- | List the transactions currently sitting in the mempool, via UTxO-RPC's
ReadMempool.
-}
utxoRpcGetMempoolTxs :: UtxoRpc -> UtxoRpcConn -> IO [GYTx]
utxoRpcGetMempoolTxs provider uc = do
  response <-
    utxoRpcCallWithReconnect uc $ \conn ->
      nonStreaming
        conn
        (rpcWith @(Protobuf ProtoSubmit.SubmitService "readMempool") def {callTimeout = utxoRpcDefaultTimeout (utxoRpcConfig provider)})
        (Proto (defMessage :: ProtoSubmit.ReadMempoolRequest))

  let items =
        getProto response ^. Submit_Fields.items

  case traverse convertTxInMempool items of
    Left err ->
      throwInvalid $ "readMempool conversion failed: " <> err
    Right txs ->
      pure txs
 where
  convertTxInMempool :: ProtoSubmit.TxInMempool -> Either String GYTx
  convertTxInMempool item =
    first show $
      txFromCBOR (item ^. Submit_Fields.nativeBytes)

--------------------------------------------------------------------------------
-- Constitution
--------------------------------------------------------------------------------

-- | The on-chain constitution, sourced from UTxO-RPC's ReadGenesis.
utxoRpcGetConstitution :: UtxoRpc -> IO GYConstitution
utxoRpcGetConstitution provider =
  withUtxoRpcConnection (utxoRpcConfig provider) $ \conn -> do
    genesis <- utxoRpcReadGenesis (utxoRpcDefaultTimeout $ utxoRpcConfig provider) conn
    either throwInvalid pure (convertConstitution (genesis ^. constitution))
 where
  convertConstitution :: ProtoCardano.Constitution -> Either String GYConstitution
  convertConstitution constitution' = do
    anchor' <-
      maybe
        (Left "UTxO-RPC genesis constitution has no anchor")
        Right
        (constitution' ^. maybe'anchor)

    anchorUrl' <-
      maybe
        (Left "UTxO-RPC constitution anchor has an invalid URL")
        Right
        (textToUrl (anchor' ^. url))

    anchorDataHash' <-
      maybe
        (Left "UTxO-RPC constitution anchor has an invalid content hash")
        Right
        (anchorDataHashFromByteString (anchor' ^. contentHash))

    let scriptHash' =
          if BS.null (constitution' ^. hash)
            then Nothing
            else
              either
                (const Nothing)
                (Just . scriptHashFromApi)
                (Api.deserialiseFromRawBytes Api.AsScriptHash (constitution' ^. hash))

    pure $
      GYConstitution
        { constitutionAnchor =
            GYAnchor anchorUrl' anchorDataHash'
        , constitutionScript =
            scriptHash'
        }
