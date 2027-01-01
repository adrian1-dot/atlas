module GeniusYield.Test.Providers.UtxoRpc (
  utxoRpcProviderTests,
) where

import Control.Concurrent (forkFinally, threadDelay)
import Control.Concurrent.Async (forConcurrently, race_, withAsync)
import Control.Exception (SomeException, bracket, finally, throwIO, try)
import Control.Lens ((?~))
import Control.Monad (forM_, forever, unless, void)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as BS16
import Data.ByteString.Short qualified as SBS
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Ratio (denominator, numerator, (%))
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32, Word64)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket (recv, sendAll)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp (TxOut (..))
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Api qualified as Ledger (DijkstraEra)
import Cardano.Ledger.Core qualified as Ledger (eraProtVerLow)
import Cardano.Ledger.Plutus qualified as Ledger (Language (..))
import Cardano.Slotting.Time (getRelativeTime)

import Network.GRPC.Client (Timeout (..), TimeoutUnit (..), TimeoutValue (..))
import Network.GRPC.Common
import Network.GRPC.Common.Protobuf
import Network.GRPC.Server (mkGrpcServer)
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.Run
import Network.GRPC.Server.StreamType

import Proto.Utxorpc.V1alpha.Cardano.Cardano qualified as PC
import Proto.Utxorpc.V1alpha.Cardano.Cardano_Fields qualified as PCF
import Proto.Utxorpc.V1alpha.Query.Query qualified as PQ
import Proto.Utxorpc.V1alpha.Query.Query_Fields qualified as PQF
import Proto.Utxorpc.V1alpha.Submit.Submit qualified as PS
import Proto.Utxorpc.V1alpha.Submit.Submit_Fields qualified as PSF
import Proto.Utxorpc.V1alpha.Sync.Sync qualified as PY
import Proto.Utxorpc.V1alpha.Sync.Sync_Fields qualified as PYF

import GeniusYield.Providers.Common (GYProviderException (..), previewEraHist)
import GeniusYield.Providers.UtxoRpc
import GeniusYield.Transaction.BodyContent (txOutToExp)
import GeniusYield.Types

utxoRpcProviderTests :: TestTree
utxoRpcProviderTests =
  testGroup
    "UtxoRpc"
    [ bigIntTests
    , addressTests
    , txOutRefTests
    , assetTests
    , datumTests
    , scriptTests
    , nativeScriptTests
    , txOutputTests
    , votingThresholdsTests
    , protocolVersionTests
    , eraHistoryTests
    , costModelTests
    , pagingTests
    , awaitTests
    , reconnectTests
    ]

--------------------------------------------------------------------------------
-- Era history
--------------------------------------------------------------------------------

eraHistoryTests :: TestTree
eraHistoryTests =
  testGroup
    "Era history"
    [ testCase "A network that starts in Conway" $
        [era "conway" (0, 0, 0) Nothing] `gives` [(0, 0, 0), (599, 599, 0), (6_000, 6_000, 10)]
    , testCase "After a hard fork, with one entry per protocol version, some without a name" $
        [ era "conway" (0, 0, 0) $ Just (600, 600, 1)
        , era "unknown" (600, 600, 1) $ Just (1_800, 1_800, 3)
        , era "unknown" (1_800, 1_800, 3) Nothing
        ]
          `gives` [(700, 700, 1), (1_800, 1_800, 3), (2_400, 2_400, 4)]
    , testCase "Slots of an earlier era have another length" $
        [era "byron" (0, 0, 0) $ Just (2_000, 100, 2), era "shelley" (2_000, 100, 2) $ Just (2_000, 100, 2), era "conway" (2_000, 100, 2) Nothing] `gives` [(50, 1_000, 1), (100, 2_000, 2), (700, 2_600, 3)]
    , testCase "The last era goes on, also if the server knows its end" $
        [era "conway" (0, 0, 0) $ Just (600, 600, 1)] `gives` [(599, 599, 0), (6_000, 6_000, 10)]
    , testCase "An era whose end is rounded down" $
        (`progress` 400) <$> convertEraHistory (genesis 100) [era "conway" (0, 0, 0) $ Just (30, 305, 1), era "unknown" (30, 305, 1) Nothing] @?= Right (Right (39.5, 1))
    , testCase "More entries than there are eras" $
        ([era "conway" (n * 600, n * 600, n) $ Just (n * 600 + 600, n * 600 + 600, n + 1) | n <- [0 .. 19]] <> [era "conway" (12_000, 12_000, 20) Nothing])
          `gives` [(0, 0, 0), (6_100, 6_100, 10), (12_600, 12_600, 21)]
    , testCase "The length of a slot is in seconds or in milliseconds" $
        forM_ [(1, Right (100, 0)), (20, Right (2_000, 0)), (100, Right (10, 0)), (200, Right (20, 0))] $ \(slotLength, expected) ->
          (`progress` 100) <$> convertEraHistory (genesis slotLength) [era "conway" (0, 0, 0) Nothing] @?= Right expected
    , testCase "The start of the network has a fraction of a second, which the server may round" $ do
        let start = "2026-12-30T22:04:43.6Z" -- of which start_time has the seconds
            history milliseconds = convertEraHistory (genesis 1_000 & PCF.systemStart .~ start) [conway & PCF.start . PCF.time .~ 1000 * systemStart + milliseconds]
        systemStartFromGenesis (genesis 1_000 & PCF.systemStart .~ start) @?= Right (posixSecondsToUTCTime $ fromIntegral systemStart + 0.6)
        systemStartFromGenesis (genesis 1_000) @?= Right (posixSecondsToUTCTime $ fromIntegral systemStart)
        either id (const "accepted") (systemStartFromGenesis $ genesis 1_000 & PCF.systemStart .~ "soon") @?= "genesis has the system_start \"soon\""
        forM_ [0, 600, 1_000] $ \milliseconds -> (`progress` 700) <$> history milliseconds @?= Right (Right (700, 1))
        either id (const "accepted") (history 1_600) @?= noStart
    , testCase "Preview, whose first eras are empty" $
        case convertEraHistory
          (genesis 1_000 & PCF.epochLength .~ 86_400)
          [ era "alonzo" (0, 0, 0) $ Just (259_200, 259_200, 3)
          , era "babbage" (259_200, 259_200, 3) $ Just (55_814_400, 55_814_400, 646)
          , era "conway" (55_814_400, 55_814_400, 646) Nothing
          ] of
          Left e -> assertFailure e
          Right history -> forM_ [0, 259_199, 259_200, 55_814_400, 132_000_000] $ \slot ->
            progress history slot @?= progress (Api.EraHistory previewEraHist) slot
    , testCase "What we can not use" $ do
        rejected (genesis 1_000) [] "there are no eras"
        rejected (genesis 1_000) [era "shelley" (1_728_000, 86_400, 4) $ Just (1_728_600, 87_000, 5), era "conway" (1_728_600, 87_000, 5) Nothing] noStart
        rejected (genesis 1_000) [era "conway" (1, 0, 0) Nothing] noStart
        rejected (genesis 1_000) [era "conway" (0, 0, 1) Nothing] noStart
        rejected (genesis 1_000) [defMessage] "an era has no start"
        rejected (genesis 1_000) [era "alonzo" (0, 0, 0) $ Just (600, 600, 1), era "conway" (1_200, 1_200, 2) Nothing] "an era does not end where the next one starts"
        rejected (genesis 1_000) [conway, era "unknown" (600, 600, 1) Nothing] "an era does not end where the next one starts"
        -- Three of the six epochs had no block.
        rejected (genesis 1_000) [era "conway" (0, 0, 0) $ Just (1_800, 3_600, 6), era "dijkstra" (1_800, 3_600, 6) Nothing] "an era is shorter than its slots"
        rejected (genesis 1_000) [era "conway" (0, 0, 0) $ Just (599, 600, 1), era "dijkstra" (599, 600, 1) Nothing] "an era is shorter than its slots"
        let alternating = [era "unknown" (n * 1_200, n * 1_200, n * 3 `div` 2 + n `mod` 2) $ Just ((n + 1) * 1_200, (n + 1) * 1_200, (n + 1) * 3 `div` 2 + (n + 1) `mod` 2) | n <- [0 .. 8]]
        rejected (genesis 1_000) (alternating <> [era "unknown" (10_800, 10_800, 14) Nothing]) "the lengths of slots or epochs changed too often"
        rejected (genesis 1_000) [era "babbage" (0, 0, 0) $ Just (600, 600, 0), era "conway" (600, 600, 0) Nothing] "the bounds of an era do not fit together"
        rejected (genesis 0) [conway] "genesis has no slot_length"
        forM_ [21, 50, 99] $ \slotLength -> rejected (genesis slotLength) [conway] $ "slot_length " <> show slotLength <> " in genesis could be seconds or milliseconds"
        rejected (genesis 1_000 & PCF.epochLength .~ 0) [conway] "genesis has no epoch_length"
        rejected (genesis 1_000 & PCF.maybe'activeSlotsCoeff .~ Nothing) [conway] "genesis has no active_slots_coeff"
        rejected (genesis 1_000 & PCF.activeSlotsCoeff . PCF.numerator .~ 0) [conway] "active_slots_coeff in genesis is not above 0"
        rejected (genesis 1_000 & PCF.startTime .~ 0) [conway] "genesis has no start time"
    ]
 where
  systemStart = 1_798_668_283
  noStart = "the first era does not start at slot 0 and the start time of genesis"
  conway = era "conway" (0, 0, 0) Nothing

  genesis :: Word32 -> PC.Genesis
  genesis slotLength =
    defMessage
      & PCF.startTime
      .~ systemStart
      & PCF.epochLength
      .~ 600
      & PCF.slotLength
      .~ slotLength
      & PCF.securityParam
      .~ 100
      & PCF.activeSlotsCoeff
      .~ (defMessage & PCF.numerator .~ 1 & PCF.denominator .~ 1)

  -- Bounds are the seconds since the start, the slot and the epoch.
  era :: Text -> (Word64, Word64, Word64) -> Maybe (Word64, Word64, Word64) -> PC.EraSummary
  era name start end = defMessage & PCF.name .~ name & PCF.start .~ bound start & PCF.maybe'end .~ (bound <$> end)

  bound (seconds, slot, epoch) = defMessage & PCF.time .~ 1000 * (systemStart + seconds) & PCF.slot .~ slot & PCF.epoch .~ epoch

  -- Of a slot: the seconds since the start and the epoch
  progress :: Api.EraHistory -> Word64 -> Either String (Rational, Word64)
  progress history slot = first show $ do
    (time, _) <- Api.getProgress (Api.SlotNo slot) history
    (Api.EpochNo epoch, _, _) <- Api.slotToEpoch (Api.SlotNo slot) history
    pure (toRational $ getRelativeTime time, epoch)

  gives eras expected = case convertEraHistory (genesis 1_000) eras of
    Left e -> assertFailure e
    Right history -> forM_ expected $ \(slot, seconds, epoch) -> progress history slot @?= Right (seconds, epoch)

  rejected genesis' eras message = either id (const "accepted") (convertEraHistory genesis' eras) @?= message

--------------------------------------------------------------------------------
-- Cost models
--------------------------------------------------------------------------------

costModelTests :: TestTree
costModelTests =
  testGroup
    "Cost models"
    [ testCase "Plutus V3 comes from the server if we do not know it" $ v3 <$> convertCostModels Nothing (Just served) @?= Right (Just $ replicate 350 3)
    , testCase "Plutus V3 is the one that we know" $ v3 <$> convertCostModels (Just $ replicate 350 4) (Just served) @?= Right (Just $ replicate 350 4)
    , testCase "The server has none for Plutus V3" $
        either id (const "accepted") (convertCostModels Nothing $ Just $ served & PCF.maybe'plutusV3 .~ Nothing) @?= "UTxO-RPC protocol parameter plutus_v3 is missing"
    ]
 where
  v3 = fmap Ledger.getCostModelParams . Map.lookup Ledger.PlutusV3 . Ledger.costModelsValid
  served = defMessage & PCF.plutusV1 .~ model 332 1 & PCF.plutusV2 .~ model 332 2 & PCF.plutusV3 .~ model 350 3
  model n x = defMessage & PCF.values .~ replicate n x

--------------------------------------------------------------------------------
-- Paging
--------------------------------------------------------------------------------

pagingTests :: TestTree
pagingTests =
  testGroup
    "Paging"
    [ testCase "A single page" $
        allPages (pages [("", ([1], ""))]) >>= (@?= [1])
    , testCase "Every page in order, also after an empty one" $
        allPages (pages [("", ([1, 2], "a")), ("a", ([], "b")), ("b", ([3], ""))]) >>= (@?= [1, 2, 3])
    , testCase "Pages that go in circles are an error" $
        try (allPages $ pages [("", ([1], "a")), ("a", ([2], "b")), ("b", ([3], "a"))]) >>= \case
          Left (GYProviderInvalidResponse _ _) -> pure ()
          Left e -> assertFailure $ "Unexpected error: " <> show e
          Right items -> assertFailure $ "Expected an error, but got " <> show items
    ]
 where
  pages :: [(Text, ([Int], Text))] -> Text -> IO ([Int], Text)
  pages answers token = maybe (assertFailure $ "Unexpected token " <> show token) pure $ lookup token answers

--------------------------------------------------------------------------------
-- Waiting for a transaction
--------------------------------------------------------------------------------

awaitTests :: TestTree
awaitTests =
  testGroup
    "Waiting for a transaction"
    [ testCase "Confirmed, although the server keeps the stream open" $
        awaitOn [[stage PS.STAGE_MEMPOOL, stage PS.STAGE_CONFIRMED, pause 40]] >>= (@?= True)
    , testCase "Confirmed after the first stream ended early" $
        awaitOn [[stage PS.STAGE_MEMPOOL], [stage PS.STAGE_CONFIRMED]] >>= (@?= True)
    , testCase "Confirmed after more time than other calls may take" $
        awaitOn [[pause 1.5, stage PS.STAGE_CONFIRMED]] >>= (@?= True)
    , testCase "Not confirmed in time" $
        awaitWithin 1 [[stage PS.STAGE_MEMPOOL, pause 5]] >>= (@?= False)
    , testCase "On chain, although the server does not know its stage" $
        awaitOnChain (const True) 30 [[stage PS.STAGE_UNSPECIFIED, pause 40]] >>= (@?= True)
    , testCase "On chain only after a while" $
        awaitOnChain (> 1) 30 [[stage PS.STAGE_UNSPECIFIED], [stage PS.STAGE_UNSPECIFIED]] >>= (@?= True)
    , testCase "On chain, after the connection went silent" $
        awaitThrough silentAtFirst (const True) 30 [] >>= (@?= True)
    ]
 where
  stage :: PS.Stage -> (NextElem (Proto PS.WaitForTxResponse) -> IO ()) -> IO ()
  stage x send = send $ NextElem $ Proto $ defMessage & PSF.stage .~ x

  pause :: Double -> (NextElem (Proto PS.WaitForTxResponse) -> IO ()) -> IO ()
  pause seconds _ = threadDelay $ round $ seconds * 1_000_000

  awaitOn = awaitWithin 30

  awaitWithin = awaitOnChain $ const False

  awaitOnChain = awaitThrough $ \serverPort act -> act serverPort $ pure ()

  -- The first connection goes silent before we ask. The second one works.
  silentAtFirst serverPort act =
    withProxy serverPort $ \port _ silence connections -> do
      confirmed <- act port silence
      connections >>= (@?= 2)
      pure confirmed

  -- Whether the transaction is confirmed within these seconds. The first argument gets the port of the server, and gives the one to
  -- connect to and what to do once connected. The second one says whether the transaction is on chain, from how often we asked for that
  -- before. There is one list for each time that we ask; other calls may take one second.
  awaitThrough :: (Socket.PortNumber -> (Socket.PortNumber -> IO () -> IO Bool) -> IO Bool) -> (Int -> Bool) -> Int -> [[(NextElem (Proto PS.WaitForTxResponse) -> IO ()) -> IO ()]] -> IO Bool
  awaitThrough through onChain seconds answers = do
    left <- newIORef answers
    asked <- newIORef (0 :: Int)
    let waitForTx _ send = do
          answer <- atomicModifyIORef' left $ \case
            [] -> ([], [])
            x : xs -> (xs, x)
          mapM_ ($ send) answer
          send NoNextElem
        readTx _ = do
          before <- atomicModifyIORef' asked $ \n -> (n + 1, n)
          if onChain before
            then pure $ Proto $ defMessage & PQF.tx .~ defMessage
            else throwIO $ GrpcException GrpcNotFound Nothing Nothing []
        queries :: Methods IO (ProtobufMethodsOf PQ.QueryService)
        queries = UnsupportedMethod $ UnsupportedMethod $ UnsupportedMethod $ UnsupportedMethod $ Method (mkNonStreaming readTx) $ UnsupportedMethod $ UnsupportedMethod NoMoreMethods
        methods :: Methods IO (ProtobufMethodsOf PS.SubmitService)
        methods = UnsupportedMethod $ UnsupportedMethod $ UnsupportedMethod $ Method (mkServerStreaming waitForTx) $ UnsupportedMethod NoMoreMethods
        config = ServerConfig {serverInsecure = Just $ InsecureConfig (Just "127.0.0.1") 0, serverSecure = Nothing}
    server <- mkGrpcServer def $ fromMethods queries <> fromMethods methods
    forkServer def config server $ \running -> do
      serverPort <- getServerPort running
      through serverPort $ \port onceConnected -> do
        let utxoRpcConfig = (defaultUtxoRpcConfig "127.0.0.1" (fromIntegral port) False 0) {utxoRpcDefaultTimeout = Just $ Timeout Second $ TimeoutValue 1}
        provider <- mkUtxoRpc utxoRpcConfig
        withUtxoRpcConnection utxoRpcConfig $ \conn -> do
          onceConnected
          try (utxoRpcAwaitTxConfirmed provider conn GYAwaitTxParameters {maxAttempts = 10 * seconds, checkInterval = 100_000, confirmations = 1} $ fst $ txOutRefToTuple mockTxOutRef) >>= \case
            Right () -> pure True
            Left (GYAwaitTxException _) -> pure False

--------------------------------------------------------------------------------
-- Reconnecting
--------------------------------------------------------------------------------

reconnectTests :: TestTree
reconnectTests =
  testGroup
    "Reconnecting"
    [ testCase "After the server says goodbye, with a reconnect policy" $
        withServer (pure ()) retrying $ \readTip goodbye _ -> do
          readTip >>= (@?= slotFromWord64 42)
          goodbye
          eventually readTip >>= (@?= slotFromWord64 42)
    , testCase "After the server says goodbye, without a reconnect policy" $
        withServer (pure ()) def $ \readTip goodbye _ -> do
          readTip >>= (@?= slotFromWord64 42)
          goodbye
          eventually readTip >>= (@?= slotFromWord64 42)
    , testCase "Calls that fail together open one new connection" $
        withServer (pure ()) retrying $ \readTip goodbye connections -> do
          _ <- readTip
          goodbye
          _ <- forConcurrently [1 .. 20 :: Int] $ \_ -> try @SomeException readTip
          _ <- eventually readTip
          connections >>= (@?= 2)
    , testCase "A call that takes too long says so" $
        withServer (threadDelay 5_000_000) retrying $ \readTip _ _ ->
          try readTip >>= \case
            Left e -> grpcError e @?= GrpcDeadlineExceeded
            Right slot -> assertFailure $ "Expected an error, but got " <> show slot
    ]
 where
  retrying = exponentialBackoff threadDelay 1 (0.1, 0.1) 100

  -- Tries for some seconds, because the first calls after the connection is lost may fail.
  eventually :: IO a -> IO a
  eventually act = go (100 :: Int)
   where
    go n =
      try act >>= \case
        Right x -> pure x
        Left (e :: SomeException)
          | n <= 0 -> assertFailure $ "No call succeeded any more, the last one failed with " <> show e
          | otherwise -> threadDelay 50_000 >> go (n - 1)

  -- Takes what the server does before it answers. Gives a call, what makes the server shut down gracefully and start again, and how many
  -- connections there have been.
  withServer beforeAnswer policy act = do
    let readTip _ = do
          () <- beforeAnswer
          pure $ Proto $ defMessage & PYF.tip .~ (defMessage & PYF.slot .~ 42) :: IO (Proto PY.ReadTipResponse)
        methods :: Methods IO (ProtobufMethodsOf PY.SyncService)
        methods = UnsupportedMethod $ UnsupportedMethod $ UnsupportedMethod $ Method (mkNonStreaming readTip) NoMoreMethods
        config = ServerConfig {serverInsecure = Just $ InsecureConfig (Just "127.0.0.1") 0, serverSecure = Nothing}
    server <- mkGrpcServer def $ fromMethods methods
    forkServer def config server $ \running -> do
      serverPort <- getServerPort running
      withProxy serverPort $ \port goodbye _ connections -> do
        let utxoRpcConfig = (defaultUtxoRpcConfig "127.0.0.1" (fromIntegral port) False 0) {utxoRpcReconnectPolicy = policy}
        withUtxoRpcConnection utxoRpcConfig $ \conn ->
          act (utxoRpcGetSlotOfCurrentBlock (Just $ Timeout Second $ TimeoutValue 1) conn) goodbye connections

{- | Stands between the client and the server, to break connections in ways that the server of grapesy can not. Gives

* its port,
* what ends all connections like a server that shuts down gracefully: with a GOAWAY frame without an error,
* what makes all connections go silent: they stay open, but nothing gets through any more,
* how many connections there have been.
-}
withProxy :: Socket.PortNumber -> (Socket.PortNumber -> IO () -> IO () -> IO Int -> IO a) -> IO a
withProxy serverPort act =
  bracket newSocket Socket.close $ \listener -> do
    Socket.bind listener $ localhost 0
    Socket.listen listener 16
    port <- Socket.socketPort listener
    open <- newIORef []
    count <- newIORef (0 :: Int)
    silenced <- newIORef 0
    let serve = forever $ do
          (client, _) <- Socket.accept listener
          atomicModifyIORef' open $ \cs -> (client : cs, ())
          number <- atomicModifyIORef' count $ \n -> (n + 1, n + 1)
          void $ flip forkFinally (\_ -> Socket.close client) $ bracket newSocket Socket.close $ \upstream -> do
            Socket.connect upstream $ localhost serverPort
            let copy from to = do
                  bytes <- Socket.recv from 65_536
                  unless (BS.null bytes) $ do
                    silent <- (number <=) <$> readIORef silenced
                    unless silent $ Socket.sendAll to bytes
                    copy from to
            race_ (copy client upstream) (copy upstream client)
        goodbye = do
          -- What belongs to the last call has to be through, or the frame would end up in the middle of another one.
          threadDelay 200_000
          clients <- atomicModifyIORef' open ([],)
          forM_ clients $ \client -> Socket.sendAll client goAway `finally` Socket.shutdown client Socket.ShutdownBoth
          threadDelay 200_000
        silence = do
          threadDelay 200_000
          readIORef count >>= writeIORef silenced
    withAsync serve $ \_ -> act port goodbye silence $ readIORef count
 where
  newSocket = Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
  localhost port = Socket.SockAddrInet port $ Socket.tupleToHostAddress (127, 0, 0, 1)
  -- 8 bytes of content, type 7, no flags, stream 0. The content is the last stream, here the highest number, and the error code 0.
  goAway = BS.pack $ [0, 0, 8, 7, 0, 0, 0, 0, 0] <> [0x7f, 0xff, 0xff, 0xff] <> [0, 0, 0, 0]

--------------------------------------------------------------------------------
-- BigInt
--------------------------------------------------------------------------------

bigIntTests :: TestTree
bigIntTests =
  testGroup
    "BigInt conversion"
    [ testCase "Int" $
        convertBigInt (mkBigInt $ PC.BigInt'Int (-42)) @?= Right (-42)
    , testCase "BigUInt" $
        convertBigInt (mkBigInt $ PC.BigInt'BigUInt (BS.pack [0x01, 0x00])) @?= Right 256
    , testCase "BigNInt" $
        convertBigInt (mkBigInt $ PC.BigInt'BigNInt (BS.pack [0x01, 0x00])) @?= Right (-256)
    , testCase "No value" $
        convertBigInt defMessage @?= Left "UTxO-RPC BigInt has no value"
    ]
 where
  mkBigInt :: PC.BigInt'BigInt -> PC.BigInt
  mkBigInt v = defMessage & PCF.maybe'bigInt ?~ v

--------------------------------------------------------------------------------
-- Address
--------------------------------------------------------------------------------

addressTests :: TestTree
addressTests =
  testGroup
    "Address conversion"
    [ testCase "Roundtrip" $
        convertAddress (convertAddressToBytes mockAddress) @?= Right mockAddress
    , testCase "Invalid bytes" $
        case convertAddress "not an address" of
          Left _ -> pure ()
          Right a -> assertFailure $ "expected decode failure, got " <> show a
    ]

--------------------------------------------------------------------------------
-- TxOutRef
--------------------------------------------------------------------------------

txOutRefTests :: TestTree
txOutRefTests =
  testGroup
    "TxOutRef conversion"
    [ testCase "Roundtrip" $
        convertTxoRef (convertTxOutRef mockTxOutRef) @?= Right mockTxOutRef
    ]

--------------------------------------------------------------------------------
-- Assets
--------------------------------------------------------------------------------

assetTests :: TestTree
assetTests =
  testGroup
    "Asset conversion"
    [ testCase "Single token" $
        convertMultiasset mockMultiasset
          @?= Right [(GYToken mockMintingPolicyId "MyToken", 1000)]
    , testCase "Empty token name" $
        convertMultiasset (mockMultiassetNamed "")
          @?= Right [(GYToken mockMintingPolicyId "", 1000)]
    ]

--------------------------------------------------------------------------------
-- Datum
--------------------------------------------------------------------------------

datumTests :: TestTree
datumTests =
  testGroup
    "Datum conversion"
    [ -- Dolos always emits a 'Datum' submessage even for outputs with no
      -- datum at all -- see the note above 'convertDatum' in the provider.
      testCase "Dolos degenerate no-datum message" $
        convertDatum defMessage @?= Right GYOutDatumNone
    , testCase "Hash-only" $
        convertDatum (defMessage & PCF.hash .~ mockDatumHashBytes)
          @?= Right (GYOutDatumHash mockDatumHash)
    , testCase "Inline" $
        convertDatum
          ( defMessage
              & PCF.maybe'payload
              ?~ defMessage
                & PCF.originalCbor
                .~ mockDatumCbor
          )
          @?= Right (GYOutDatumInline mockDatum)
    ]

--------------------------------------------------------------------------------
-- Script
--------------------------------------------------------------------------------

scriptTests :: TestTree
scriptTests =
  testGroup
    "Script conversion"
    [ testCase "PlutusV1" $
        convertScript (mkScript $ PC.Script'PlutusV1 mockScriptBytes)
          @?= Right (GYPlutusScript $ scriptFromSerialisedScript @'PlutusV1 $ SBS.toShort mockScriptBytes)
    , testCase "PlutusV2" $
        convertScript (mkScript $ PC.Script'PlutusV2 mockScriptBytes)
          @?= Right (GYPlutusScript $ scriptFromSerialisedScript @'PlutusV2 $ SBS.toShort mockScriptBytes)
    , testCase "PlutusV3" $
        convertScript (mkScript $ PC.Script'PlutusV3 mockScriptBytes)
          @?= Right (GYPlutusScript $ scriptFromSerialisedScript @'PlutusV3 $ SBS.toShort mockScriptBytes)
    , testCase "PlutusV4" $
        convertScript (mkScript $ PC.Script'PlutusV4 mockScriptBytes)
          @?= Right (GYPlutusScript $ scriptFromSerialisedScript @'PlutusV4 $ SBS.toShort mockScriptBytes)
    , testCase "Native" $
        convertScript (mkScript $ PC.Script'Native mockPubkeyNativeScript)
          @?= (GYSimpleScript <$> convertNativeScript mockPubkeyNativeScript)
    ]
 where
  mkScript :: PC.Script'Script -> PC.Script
  mkScript v = defMessage & PCF.maybe'script ?~ v

--------------------------------------------------------------------------------
-- Native script
--------------------------------------------------------------------------------

nativeScriptTests :: TestTree
nativeScriptTests =
  testGroup
    "Native script conversion"
    [ testCase "ScriptPubkey" $
        convertNativeScript mockPubkeyNativeScript
          @?= Right (RequireSignature $ paymentKeyHashFromApi $ either (error . show) id $ Api.deserialiseFromRawBytes (Api.AsHash Api.AsPaymentKey) mockKeyHashBytes)
    , testCase "ScriptAll" $
        convertNativeScript (mkNative $ PC.NativeScript'ScriptAll mockNativeScriptList)
          @?= (RequireAllOf <$> traverse convertNativeScript [mockPubkeyNativeScript])
    , testCase "ScriptAny" $
        convertNativeScript (mkNative $ PC.NativeScript'ScriptAny mockNativeScriptList)
          @?= (RequireAnyOf <$> traverse convertNativeScript [mockPubkeyNativeScript])
    , testCase "ScriptNOfK" $
        convertNativeScript (mkNative $ PC.NativeScript'ScriptNOfK mockScriptNOfK)
          @?= (RequireMOf 1 <$> traverse convertNativeScript [mockPubkeyNativeScript])
    , testCase "InvalidBefore" $
        convertNativeScript (mkNative $ PC.NativeScript'InvalidBefore 100)
          @?= Right (RequireTimeAfter $ slotFromWord64 100)
    , testCase "InvalidHereafter" $
        convertNativeScript (mkNative $ PC.NativeScript'InvalidHereafter 200)
          @?= Right (RequireTimeBefore $ slotFromWord64 200)
    ]
 where
  mkNative :: PC.NativeScript'NativeScript -> PC.NativeScript
  mkNative v = defMessage & PCF.maybe'nativeScript ?~ v

--------------------------------------------------------------------------------
-- TxOutput
--------------------------------------------------------------------------------

txOutputTests :: TestTree
txOutputTests =
  testGroup
    "TxOutput conversion"
    [ testCase "Simplest case" $
        convertTxOutput mockTxOutRef (mkTxOutput 100_000_000 [] Nothing Nothing)
          @?= Right
            GYUTxO
              { utxoRef = mockTxOutRef
              , utxoAddress = mockAddress
              , utxoValue = valueFromLovelace 100_000_000
              , utxoOutDatum = GYOutDatumNone
              , utxoRefScript = Nothing
              }
    , testCase "With native asset" $
        convertTxOutput mockTxOutRef (mkTxOutput 100_000_000 [mockMultiasset] Nothing Nothing)
          @?= Right
            GYUTxO
              { utxoRef = mockTxOutRef
              , utxoAddress = mockAddress
              , utxoValue = valueFromList [(GYLovelace, 100_000_000), (GYToken mockMintingPolicyId "MyToken", 1000)]
              , utxoOutDatum = GYOutDatumNone
              , utxoRefScript = Nothing
              }
    , testCase "With datum hash" $
        convertTxOutput mockTxOutRef (mkTxOutput 0 [] (Just $ defMessage & PCF.hash .~ mockDatumHashBytes) Nothing)
          @?= Right
            GYUTxO
              { utxoRef = mockTxOutRef
              , utxoAddress = mockAddress
              , utxoValue = valueFromLovelace 0
              , utxoOutDatum = GYOutDatumHash mockDatumHash
              , utxoRefScript = Nothing
              }
    , testCase "With ref script" $
        convertTxOutput mockTxOutRef (mkTxOutput 0 [] Nothing (Just $ defMessage & PCF.maybe'script ?~ PC.Script'PlutusV2 mockScriptBytes))
          @?= Right
            GYUTxO
              { utxoRef = mockTxOutRef
              , utxoAddress = mockAddress
              , utxoValue = valueFromLovelace 0
              , utxoOutDatum = GYOutDatumNone
              , utxoRefScript = Just $ GYPlutusScript $ scriptFromSerialisedScript @'PlutusV2 $ SBS.toShort mockScriptBytes
              }
    , testCase "A simple script with a guard comes from the bytes of the output" $ do
        -- The guard has no value in the answer, or is left out of its list.
        let unknown = defMessage :: PC.NativeScript
            incomplete = mkNative $ PC.NativeScript'ScriptAll $ defMessage & PCF.items .~ [mockPubkeyNativeScript]
        forM_ [Just unknown, Just incomplete, Nothing] $ \parsed ->
          (utxoRefScript <$> convertUtxoData (mkItem (serialised $ GYSimpleScript guarded) parsed))
            @?= Right (Just $ GYSimpleScript guarded)
    , testCase "Without the bytes, a script with a guard is an error" $
        assertBool "It has no script" $
          isLeft $
            convertUtxoData $
              mkItem mempty $
                Just defMessage
    , testCase "With bytes that can not be read, a simple script is an error" $
        assertBool "It has no script" $
          isLeft $
            convertUtxoData $
              mkItem "not an output" $
                Just mockPubkeyNativeScript
    , testCase "A simple script in an output that only earlier eras accept" $ do
        -- The amount is @[coin, {}]@. The Conway era accepts that, the Dijkstra era does not.
        let script = "\x82\x00\x82\x00\x58\x1c" <> mockKeyHashBytes
            addr = convertAddressToBytes mockAddress
            bytes = "\xa3\x00\x58" <> BS.singleton (fromIntegral $ BS.length addr) <> addr <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0" <> "\x03\xd8\x18\x58" <> BS.singleton (fromIntegral $ BS.length script) <> script
        (utxoRefScript <$> convertUtxoData (mkItem bytes $ Just mockPubkeyNativeScript))
          @?= (Just . GYSimpleScript <$> convertNativeScript mockPubkeyNativeScript)
    , testCase "A datum hash stays one, although the answer has the datum too" $ do
        -- Dolos adds the datum to the answer if it knows it. So only the bytes of the output tell this from an inline datum.
        let datum = defMessage & PCF.hash .~ mockDatumHashBytes & PCF.maybe'payload ?~ defMessage & PCF.originalCbor .~ mockDatumCbor
            convert :: GYTxOutUseInlineDatum 'PlutusV3 -> Either String GYOutDatum
            convert how =
              utxoOutDatum
                <$> convertUtxoData (mkItemOf (serialisedOutput $ mkGYTxOutNoDatum mockAddress (valueFromLovelace 2_000_000) & \o -> o {gyTxOutDatum = Just (mockDatum, how)}) $ mkTxOutput 0 [] (Just datum) Nothing)
        convert GYTxOutDontUseInlineDatum @?= Right (GYOutDatumHash $ hashDatum mockDatum)
        convert GYTxOutUseInlineDatum @?= Right (GYOutDatumInline mockDatum)
    , testCase "Other scripts still come from the answer" $ do
        convertUtxoData (mkItem mempty $ Just mockPubkeyNativeScript) @?= convertTxOutput mockTxOutRef (mkTxOutput 0 [] Nothing $ Just $ native mockPubkeyNativeScript)
        let plutus = defMessage & PCF.maybe'script ?~ PC.Script'PlutusV4 mockScriptBytes
        (utxoRefScript <$> convertUtxoData (mkItemWith (serialised $ GYPlutusScript $ scriptFromSerialisedScript @'PlutusV4 $ SBS.toShort mockScriptBytes) $ Just plutus))
          @?= Right (Just $ GYPlutusScript $ scriptFromSerialisedScript @'PlutusV4 $ SBS.toShort mockScriptBytes)
    ]
 where
  guarded = RequireAllOf [RequireGuard $ GYPaymentCredentialByKey "966e394a544f242081e41d1965137b1bb412ac230d40ed5407821c37", RequireTimeAfter $ slotFromApi 7]

  mkNative v = defMessage & PCF.maybe'nativeScript ?~ v
  native v = defMessage & PCF.maybe'script ?~ PC.Script'Native v

  mkItem bytes = mkItemWith bytes . fmap native

  mkItemWith :: ByteString -> Maybe PC.Script -> PQ.AnyUtxoData
  mkItemWith bytes script = mkItemOf bytes $ mkTxOutput 0 [] Nothing script

  mkItemOf :: ByteString -> PC.TxOutput -> PQ.AnyUtxoData
  mkItemOf bytes output =
    defMessage
      & PQF.nativeBytes
      .~ bytes
      & PQF.txoRef
      .~ convertTxOutRef mockTxOutRef
      & PQF.maybe'parsedState
      ?~ PQ.AnyUtxoData'Cardano output

  serialised :: GYAnyScript -> ByteString
  serialised script = serialisedOutput (mkGYTxOutNoDatum @'PlutusV3 mockAddress $ valueFromLovelace 2_000_000) {gyTxOutRefS = Just script}

  serialisedOutput :: GYTxOut v -> ByteString
  serialisedOutput output =
    case txOutToExp @Exp.DijkstraEra output of
      Just (Exp.TxOut out, _) -> Ledger.serialize' (Ledger.eraProtVerLow @Ledger.DijkstraEra) out
      Nothing -> error "absurd: the Dijkstra era has all scripts"

  mkTxOutput :: Integer -> [PC.Multiasset] -> Maybe PC.Datum -> Maybe PC.Script -> PC.TxOutput
  mkTxOutput lovelace multiassets mDatum mScript =
    defMessage
      & PCF.address
      .~ convertAddressToBytes mockAddress
      & PCF.coin
      .~ (defMessage & PCF.maybe'bigInt ?~ PC.BigInt'Int (fromIntegral lovelace))
      & PCF.assets
      .~ multiassets
      & PCF.maybe'datum
      .~ mDatum
      & PCF.maybe'script
      .~ mScript

--------------------------------------------------------------------------------
-- Voting thresholds
--
-- 'convertPoolVotingThresholds'/'convertDRepVotingThresholds' hand-map a flat
-- 'repeated RationalNumber' list to named fields by index, per an
-- undocumented ordering inferred from Dolos's own construction (see the note
-- in the provider). That makes them the highest-risk hand-rolled parsers in
-- this module, so they get dedicated regression coverage for both the
-- correct-length happy path and the wrong-length failure.
--------------------------------------------------------------------------------

votingThresholdsTests :: TestTree
votingThresholdsTests =
  testGroup
    "Voting thresholds conversion"
    [ testCase "PoolVotingThresholds happy path" $
        convertPoolVotingThresholds (Just $ mkThresholds [1 % 10, 2 % 10, 3 % 10, 4 % 10, 5 % 10])
          @?= Right
            Ledger.PoolVotingThresholds
              { Ledger.pvtMotionNoConfidence = unitInterval (1 % 10)
              , Ledger.pvtCommitteeNormal = unitInterval (2 % 10)
              , Ledger.pvtCommitteeNoConfidence = unitInterval (3 % 10)
              , Ledger.pvtHardForkInitiation = unitInterval (4 % 10)
              , Ledger.pvtPPSecurityGroup = unitInterval (5 % 10)
              }
    , testCase "PoolVotingThresholds wrong length" $
        convertPoolVotingThresholds (Just $ mkThresholds [1 % 10, 2 % 10])
          @?= Left "UTxO-RPC protocol parameter pool_voting_thresholds has 2 values, expected 5"
    , testCase "PoolVotingThresholds missing" $
        convertPoolVotingThresholds Nothing
          @?= Left "UTxO-RPC protocol parameter pool_voting_thresholds is missing"
    , testCase "DRepVotingThresholds happy path" $
        convertDRepVotingThresholds (Just $ mkThresholds (fmap (% 100) [1 .. 10]))
          @?= Right
            Ledger.DRepVotingThresholds
              { Ledger.dvtMotionNoConfidence = unitInterval (1 % 100)
              , Ledger.dvtCommitteeNormal = unitInterval (2 % 100)
              , Ledger.dvtCommitteeNoConfidence = unitInterval (3 % 100)
              , Ledger.dvtUpdateToConstitution = unitInterval (4 % 100)
              , Ledger.dvtHardForkInitiation = unitInterval (5 % 100)
              , Ledger.dvtPPNetworkGroup = unitInterval (6 % 100)
              , Ledger.dvtPPEconomicGroup = unitInterval (7 % 100)
              , Ledger.dvtPPTechnicalGroup = unitInterval (8 % 100)
              , Ledger.dvtPPGovGroup = unitInterval (9 % 100)
              , Ledger.dvtTreasuryWithdrawal = unitInterval (10 % 100)
              }
    , testCase "DRepVotingThresholds wrong length" $
        convertDRepVotingThresholds (Just $ mkThresholds [1 % 10])
          @?= Left "UTxO-RPC protocol parameter drep_voting_thresholds has 1 values, expected 10"
    , testCase "DRepVotingThresholds missing" $
        convertDRepVotingThresholds Nothing
          @?= Left "UTxO-RPC protocol parameter drep_voting_thresholds is missing"
    ]
 where
  unitInterval :: Rational -> Ledger.UnitInterval
  unitInterval = fromJust . Ledger.boundRational

  mkThresholds :: [Rational] -> PC.VotingThresholds
  mkThresholds rs =
    defMessage
      & PCF.thresholds
      .~ fmap toRationalNumber rs

  toRationalNumber :: Rational -> PC.RationalNumber
  toRationalNumber r =
    defMessage
      & PCF.numerator
      .~ fromIntegral (numerator r)
      & PCF.denominator
      .~ fromIntegral (denominator r)

--------------------------------------------------------------------------------
-- Protocol version. 12 is the Dijkstra hard fork.
--------------------------------------------------------------------------------

protocolVersionTests :: TestTree
protocolVersionTests =
  testGroup
    "Protocol version conversion"
    [ testCase "Version 11" $ convert 11 @?= Right (Ledger.ProtVer (natVersion @11) 0)
    , testCase "Version 12" $ convert 12 @?= Right (Ledger.ProtVer (natVersion @12) 0)
    ]
 where
  convert major = convertProtocolVersion $ Just $ defMessage & PCF.major .~ major

--------------------------------------------------------------------------------
-- Mock values
--------------------------------------------------------------------------------

mockAddress :: GYAddress
mockAddress = unsafeAddressFromText "addr_test1qp3fx29hm39xvyeer3v5xalcpmye7078vz09uylzuvxgqy0ma9xfzua4lag9wwgwk059k07f3kf46cjvx5ldmknqh7xqmg5pu4"

mockTxOutRef :: GYTxOutRef
mockTxOutRef = "4293386fef391299c9886dc0ef3e8676cbdbc2c9f2773507f1f838e00043a189#0"

mockPolicyIdBytes :: ByteString
mockPolicyIdBytes = BS.replicate 28 0x11

mockMintingPolicyId :: GYMintingPolicyId
mockMintingPolicyId =
  mintingPolicyIdFromApi $
    either (error . show) id $
      Api.deserialiseFromRawBytes Api.AsPolicyId mockPolicyIdBytes

mockMultiasset :: PC.Multiasset
mockMultiasset = mockMultiassetNamed "MyToken"

mockMultiassetNamed :: ByteString -> PC.Multiasset
mockMultiassetNamed tokenName =
  defMessage
    & PCF.policyId
    .~ mockPolicyIdBytes
    & PCF.assets
    .~ [ defMessage
           & PCF.name
           .~ tokenName
           & PCF.outputCoin
           .~ (defMessage & PCF.maybe'bigInt ?~ PC.BigInt'Int 1000)
       ]

mockDatumHashBytes :: ByteString
mockDatumHashBytes = BS.replicate 32 0x22

mockDatumHash :: GYDatumHash
mockDatumHash =
  datumHashFromApi $
    either (error . show) id $
      Api.deserialiseFromRawBytes (Api.AsHash Api.AsScriptData) mockDatumHashBytes

-- | A known-good CBOR encoding of @Constr 0 [Constr 0 [I 48]]@.
mockDatumCbor :: ByteString
mockDatumCbor = either (error . show) id $ BS16.decode "d8799fd8799f1830ffff"

mockDatum :: GYDatum
mockDatum =
  datumFromApi' $
    either (error . show) id $
      Api.deserialiseFromCBOR Api.AsHashableScriptData mockDatumCbor

mockScriptBytes :: ByteString
mockScriptBytes = BS.pack [0x01, 0x02, 0x03, 0x04]

mockKeyHashBytes :: ByteString
mockKeyHashBytes = BS.replicate 28 0x33

mockPubkeyNativeScript :: PC.NativeScript
mockPubkeyNativeScript =
  defMessage
    & PCF.maybe'nativeScript
    ?~ PC.NativeScript'ScriptPubkey mockKeyHashBytes

mockNativeScriptList :: PC.NativeScriptList
mockNativeScriptList =
  defMessage
    & PCF.items
    .~ [mockPubkeyNativeScript]

mockScriptNOfK :: PC.ScriptNOfK
mockScriptNOfK =
  defMessage
    & PCF.k
    .~ 1
    & PCF.scripts
    .~ [mockPubkeyNativeScript]
