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

  -- * Exception
  CardanoQueryException (..),
) where

import Control.Exception (
  Exception,
  throwIO,
 )

import Cardano.Api qualified as Api
import Ouroboros.Network.Protocol.LocalStateQuery.Type qualified as Ouroboros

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
  queryEra info >>= \case
    GYConway -> Left <$> run Api.ShelleyBasedEraConway conway
    GYDijkstra -> Right <$> run Api.ShelleyBasedEraDijkstra dijkstra
 where
  run :: Api.ShelleyBasedEra era -> Api.QueryInShelleyBasedEra era a -> IO a
  run sbe q =
    queryCardanoMode info (Api.QueryInEra $ Api.QueryInShelleyBasedEra sbe q)
      >>= either (throwIO . CardanoQueryException . show) pure

-- | Like 'queryInEra', for a query with the same answer in every era.
queryInAnyEra :: Api.LocalNodeConnectInfo -> (forall era. Api.QueryInShelleyBasedEra era a) -> IO a
queryInAnyEra info q = either id id <$> queryInEra info q q

queryUTxO :: Api.LocalNodeConnectInfo -> Api.QueryUTxOFilter -> IO GYUTxOs
queryUTxO info q = either utxosFromApi utxosFromApi <$> queryInEra info (Api.QueryUTxO q) (Api.QueryUTxO q)
