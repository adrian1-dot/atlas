{- |
Module      : GeniusYield.CardanoApi.Query
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.CardanoApi.Query (
  -- * Low-level query runners
  queryCardanoMode,
  queryEra,
  queryInEra,
  queryInAnyEra,
  queryUTxO,
  queryMempoolTxs,

  -- * Exception
  CardanoQueryException (..),
) where

import Control.Exception (
  Exception,
  throwIO,
 )

import Cardano.Api qualified as Api
import Data.IORef (modifyIORef', newIORef, readIORef)
import Ouroboros.Network.Protocol.LocalStateQuery.Type qualified as Ouroboros
import Ouroboros.Network.Protocol.LocalTxMonitor.Client qualified as TxMonitor

import GeniusYield.Types

-------------------------------------------------------------------------------
-- Exception
-------------------------------------------------------------------------------

newtype CardanoQueryException = CardanoQueryException String
  deriving stock Show
  deriving anyclass Exception

-------------------------------------------------------------------------------
-- Low-level query runners
-------------------------------------------------------------------------------

queryCardanoMode :: Api.LocalNodeConnectInfo -> Api.QueryInMode a -> IO a
queryCardanoMode info q = do
  e <- Api.runExceptT $ Api.queryNodeLocalState info Ouroboros.VolatileTip q
  case e of
    Left err -> throwIO $ CardanoQueryException $ show err
    Right x -> return x

-- | The era that the ledger of the node is in.
queryEra :: Api.LocalNodeConnectInfo -> IO GYEra
queryEra info =
  queryCardanoMode info Api.QueryCurrentEra >>= \case
    Api.AnyCardanoEra Api.ConwayEra -> pure GYConway
    Api.AnyCardanoEra Api.DijkstraEra -> pure GYDijkstra
    era -> throwIO $ CardanoQueryException $ "The node is in an era that is not supported: " <> show era

{- | Runs the query for the era that the ledger is in. A node only answers queries for its current era.

Use 'queryInAnyEra' if the answer does not depend on the era.
-}
queryInEra ::
  Api.LocalNodeConnectInfo ->
  Api.QueryInShelleyBasedEra Api.ConwayEra a ->
  Api.QueryInShelleyBasedEra Api.DijkstraEra b ->
  IO (Either a b)
queryInEra info conway dijkstra =
  -- The hard fork, or a rollback over it, can happen between the two queries.
  attempt >>= either (const $ attempt >>= either (throwIO . CardanoQueryException . show) pure) pure
 where
  attempt =
    queryEra info >>= \case
      GYConway -> fmap Left <$> run Api.ShelleyBasedEraConway conway
      GYDijkstra -> fmap Right <$> run Api.ShelleyBasedEraDijkstra dijkstra

  run :: Api.ShelleyBasedEra era -> Api.QueryInShelleyBasedEra era a -> IO (Either Api.EraMismatch a)
  run sbe q = queryCardanoMode info (Api.QueryInEra $ Api.QueryInShelleyBasedEra sbe q)

-- | Like 'queryInEra', for a query with the same answer in every era.
queryInAnyEra :: Api.LocalNodeConnectInfo -> (forall era. Api.QueryInShelleyBasedEra era a) -> IO a
queryInAnyEra info q = either id id <$> queryInEra info q q

-- | All transactions in the mempool of the node, in one snapshot.
queryMempoolTxs :: Api.LocalNodeConnectInfo -> IO [Api.TxInMode]
queryMempoolTxs info = do
  txsRef <- newIORef []
  let nextTx =
        pure $ TxMonitor.SendMsgNextTx $ \case
          Just tx -> modifyIORef' txsRef (tx :) >> nextTx
          Nothing -> pure $ TxMonitor.SendMsgRelease $ pure $ TxMonitor.SendMsgDone ()
  Api.connectToLocalNode
    info
    Api.LocalNodeClientProtocols
      { localChainSyncClient = Api.NoLocalChainSyncClient
      , localTxSubmissionClient = Nothing
      , localStateQueryClient = Nothing
      , localTxMonitoringClient = Just $ TxMonitor.LocalTxMonitorClient $ pure $ TxMonitor.SendMsgAcquire $ const nextTx
      }
  reverse <$> readIORef txsRef

queryUTxO :: Api.LocalNodeConnectInfo -> Api.QueryUTxOFilter -> IO GYUTxOs
queryUTxO info q = either utxosFromApi utxosFromApi <$> queryInEra info (Api.QueryUTxO q) (Api.QueryUTxO q)
