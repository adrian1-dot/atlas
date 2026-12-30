{- |
Module      : GeniusYield.Providers.Node
Description : Providers using local @cardano-node@ connection.
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Providers.Node (
  nodeSubmitTx,
  nodeSlotActions,
  nodeGetParameters,
  nodeGetSlotOfCurrentBlock,
  nodeStakeAddressInfo,
  nodeStakePools,
  nodeGetGovState,
  nodeGetDRepState,
  nodeGetDRepsState,
  nodeConstitution,
  nodeProposals,
  nodeCommitteeMembersState,
  nodeMempoolTxs,

  -- * Auxiliary
  networkIdToLocalNodeConnectInfo,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Api.State.Query qualified as Ledger
import Cardano.Ledger.Core qualified as Ledger (downgradePParams)
import Cardano.Slotting.Time (SystemStart)
import Control.Exception (throwIO)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Txt
import GeniusYield.CardanoApi.Query
import GeniusYield.Providers.Common (GYProviderException (..), SubmitTxException (SubmitTxException), makeLastEraEndUnbounded)
import GeniusYield.Types

-------------------------------------------------------------------------------
-- Submit
-------------------------------------------------------------------------------

nodeSubmitTx :: Api.LocalNodeConnectInfo -> GYSubmitTx
nodeSubmitTx info tx = do
  -- The node also accepts transactions of the era before its own.
  res <- Api.submitTxToNodeLocal info $ Api.TxInMode Api.ShelleyBasedEraConway (txToApi tx)
  case res of
    Api.TxSubmitSuccess -> return $ txIdFromApi $ Api.getTxId $ Api.getTxBody $ txToApi tx
    Api.TxSubmitFail err -> throwIO $ SubmitTxException $ Txt.pack $ show err
    Api.TxSubmitError err -> throwIO err

-------------------------------------------------------------------------------
-- Current slot
-------------------------------------------------------------------------------

nodeGetSlotOfCurrentBlock :: Api.LocalNodeConnectInfo -> IO GYSlot
nodeGetSlotOfCurrentBlock info = do
  Api.ChainTip s _ _ <- Api.getLocalChainTip info
  return $ slotFromApi s

nodeSlotActions :: Api.LocalNodeConnectInfo -> GYSlotActions
nodeSlotActions info =
  GYSlotActions
    { gyGetSlotOfCurrentBlock' = getSlotOfCurrentBlock
    , gyWaitForNextBlock' = gyWaitForNextBlockDefault getSlotOfCurrentBlock
    , gyWaitUntilSlot' = gyWaitUntilSlotDefault getSlotOfCurrentBlock
    }
 where
  getSlotOfCurrentBlock = nodeGetSlotOfCurrentBlock info

-------------------------------------------------------------------------------
-- Parameters
-------------------------------------------------------------------------------

nodeGetParameters :: Api.LocalNodeConnectInfo -> IO GYGetParameters
nodeGetParameters info = makeGetParameters (nodeGetProtocolParameters info) (systemStart info) (eraHistory info) (nodeGetSlotOfCurrentBlock info)

-- | In the Dijkstra era, the parameters that the Conway era does not have are left out.
nodeGetProtocolParameters :: Api.LocalNodeConnectInfo -> IO ApiProtocolParameters
nodeGetProtocolParameters info = either id (Ledger.downgradePParams ()) <$> queryInEra info Api.QueryProtocolParameters Api.QueryProtocolParameters

nodeGetGovState :: Api.LocalNodeConnectInfo -> IO (Maybe GYGovState)
nodeGetGovState info =
  queryInEra info Api.QueryGovState Api.QueryGovState >>= \case
    Left govState' -> pure $ Just $ govStateFromLedger govState'
    Right _ -> throwIO $ GYProviderUnsupportedOperation "Node" "gyGetGovState in the Dijkstra era"

nodeGetDRepState :: Api.LocalNodeConnectInfo -> GYCredential 'GYKeyRoleDRep -> IO (Maybe GYDRepState)
nodeGetDRepState info drep = do
  mcredState <- queryInAnyEra info $ Api.QueryDRepState (Set.singleton $ credentialToLedger drep)
  pure $ listToMaybe $ map snd $ Map.toList $ Map.map drepStateFromLedger mcredState

nodeGetDRepsState :: Api.LocalNodeConnectInfo -> Set.Set (GYCredential 'GYKeyRoleDRep) -> IO (Map.Map (GYCredential 'GYKeyRoleDRep) (Maybe GYDRepState))
nodeGetDRepsState info dreps = do
  mcredState <- queryInAnyEra info $ Api.QueryDRepState (Set.map credentialToLedger dreps)
  let gymcredState = Map.foldlWithKey' (\m k v -> Map.insert (credentialFromLedger k) (Just $ drepStateFromLedger v) m) Map.empty mcredState
  pure $ Set.foldl' (\mapAcc drep -> if Map.member drep mapAcc then mapAcc else Map.insert drep Nothing mapAcc) gymcredState dreps

nodeConstitution :: Api.LocalNodeConnectInfo -> IO GYConstitution
nodeConstitution info = either constitutionFromLedger constitutionFromLedger <$> queryInEra info Api.QueryConstitution Api.QueryConstitution

nodeProposals :: Api.LocalNodeConnectInfo -> Set.Set GYGovActionId -> IO (Seq.Seq GYGovActionState)
nodeProposals info (Set.map govActionIdToLedger -> proposals) = do
  either (fmap govActionStateFromLedger) (fmap govActionStateFromDijkstraLedger) <$> queryInEra info (Api.QueryProposals proposals) (Api.QueryProposals proposals)

nodeCommitteeMembersState :: Api.LocalNodeConnectInfo -> IO Ledger.CommitteeMembersState
nodeCommitteeMembersState info = queryInAnyEra info $ Api.QueryCommitteeMembersState mempty mempty mempty

nodeStakePools :: Api.LocalNodeConnectInfo -> IO (Set.Set (Api.Hash Api.StakePoolKey))
nodeStakePools info = queryInAnyEra info Api.QueryStakePools

nodeStakeAddressInfo :: Api.LocalNodeConnectInfo -> GYStakeAddress -> IO (Maybe GYStakeAddressInfo)
nodeStakeAddressInfo info saddr = resolveStakeAddressInfoFromApi saddr <$> queryInAnyEra info (Api.QueryStakeAddresses (Set.singleton $ stakeCredentialToApi $ stakeAddressToCredential saddr) (Api.localNodeNetworkId info))

resolveStakeAddressInfoFromApi :: GYStakeAddress -> (Map.Map Api.StakeAddress Ledger.Coin, Map.Map Api.StakeAddress (Api.Hash Api.StakePoolKey)) -> Maybe GYStakeAddressInfo
resolveStakeAddressInfoFromApi (stakeAddressToApi -> stakeAddr) (rewards, delegations) =
  if Map.member stakeAddr rewards
    then
      Just $
        GYStakeAddressInfo
          { gyStakeAddressInfoAvailableRewards = fromIntegral $ Map.findWithDefault 0 stakeAddr rewards
          , gyStakeAddressInfoDelegatedPool = stakePoolIdFromApi <$> Map.lookup stakeAddr delegations
          }
    else Nothing

systemStart :: Api.LocalNodeConnectInfo -> IO SystemStart
systemStart info = queryCardanoMode info Api.QuerySystemStart

eraHistory :: Api.LocalNodeConnectInfo -> IO Api.EraHistory
eraHistory info = makeLastEraEndUnbounded <$> queryCardanoMode info Api.QueryEraHistory

nodeMempoolTxs :: Api.LocalNodeConnectInfo -> IO [GYTx]
nodeMempoolTxs info = do
  apiTxs <- go []
  pure $ mapMaybe getGYTx apiTxs
 where
  go acc = do
    apiTx <- Api.queryTxMonitoringLocal info Api.LocalTxMonitoringSendNextTx
    case apiTx of
      Api.LocalTxMonitoringNextTx mnextTx _slotNo -> case mnextTx of
        Just nextTx -> go (nextTx : acc)
        Nothing -> return $ finaliseAcc acc
      _anyOther -> return $ finaliseAcc acc
   where
    finaliseAcc = reverse
  getGYTx :: Api.TxInMode -> Maybe GYTx
  getGYTx (Api.TxInMode Api.ShelleyBasedEraConway tx) = Just $ txFromApi tx
  getGYTx _anyOther = Nothing

-------------------------------------------------------------------------------
-- Auxiliary functions
-------------------------------------------------------------------------------

-- | Constructs the connection info to a local node.
networkIdToLocalNodeConnectInfo ::
  -- | The network identifier.
  GYNetworkId ->
  -- | Path to the local node socket.
  FilePath ->
  Api.LocalNodeConnectInfo
networkIdToLocalNodeConnectInfo nid nodeSocket =
  Api.LocalNodeConnectInfo
    { localConsensusModeParams = Api.CardanoModeParams $ networkIdToEpochSlots nid
    , localNodeNetworkId = networkIdToApi nid
    , localNodeSocketPath = Api.File nodeSocket
    }
