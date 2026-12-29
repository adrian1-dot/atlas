{- |
Module      : GeniusYield.Types.Certificate
Copyright   : (c) 2025 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Types.Pool (
  GYStakePoolRelay (..),
  GYPoolParams (..),
  poolParamsToLedger,
  poolParamsFromLedger,
) where

import Cardano.Api qualified as Api
import Cardano.Base.Bytes (byteArrayFromByteString, byteArrayToByteString)
import Cardano.Base.IP (mkIPv4, mkIPv6, unIPv4, unIPv6)
import Cardano.Ledger.Address qualified as Ledger
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.State qualified as Ledger
import Data.IP (IPv4, IPv6)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import GHC.IsList (IsList (..))
import GHC.Natural (Natural)
import GeniusYield.Imports (Generic, Set)
import GeniusYield.Types.Address
import GeniusYield.Types.Anchor
import GeniusYield.Types.KeyHash
import GeniusYield.Types.KeyRole

data GYStakePoolRelay
  = -- | One or both of IPv4 & IPv6
    GYSingleHostAddr !(Maybe Port) !(Maybe IPv4) !(Maybe IPv6)
  | -- | An @A@ or @AAAA@ DNS record
    GYSingleHostName !(Maybe Port) !DnsName
  | -- | A @SRV@ DNS record
    GYMultiHostName !DnsName
  deriving (Eq, Ord, Generic, Show)

-- | Stake pool parameters.
data GYPoolParams = GYPoolParams
  { poolId :: !(GYKeyHash 'GYKeyRoleStakePool)
  , poolVrf :: !(GYVRFVerKeyHash 'GYKeyRoleVRFStakePool)
  , poolPledge :: !Natural
  , poolCost :: !Natural
  , poolMargin :: !UnitInterval
  , poolRewardAccount :: !GYStakeAddress
  , poolOwners :: !(Set (GYKeyHash 'GYKeyRoleStaking))
  , poolRelays :: ![GYStakePoolRelay]
  , poolMetadata :: !(Maybe GYAnchor)
  }
  deriving stock (Show, Eq, Ord)

poolParamsToLedger :: GYPoolParams -> Ledger.StakePoolParams era
poolParamsToLedger GYPoolParams {..} =
  Ledger.StakePoolParams
    { Ledger.sppId = keyHashToLedger poolId
    , Ledger.sppVrf = vrfVerKeyHashToLedger poolVrf
    , Ledger.sppBlsKey = SNothing -- Dijkstra only
    , Ledger.sppPledge = fromIntegral poolPledge
    , Ledger.sppCost = fromIntegral poolCost
    , Ledger.sppMargin = poolMargin
    , Ledger.sppAccountAddress = stakeAddressToLedger poolRewardAccount
    , Ledger.sppOwners = Set.map keyHashToLedger poolOwners
    , Ledger.sppRelays = fromList $ relayToLedger <$> poolRelays
    , Ledger.sppMetadata = ms $ anchorToLedgerPoolMetadata <$> poolMetadata
    }
 where
  relayToLedger :: GYStakePoolRelay -> Ledger.StakePoolRelay
  relayToLedger = \case
    GYSingleHostAddr port ipv4 ipv6 ->
      Ledger.SingleHostAddr (ms port) (ms $ mkIPv4 <$> ipv4) (ms $ mkIPv6 <$> ipv6)
    GYSingleHostName port dnsName ->
      Ledger.SingleHostName (ms port) dnsName
    GYMultiHostName dnsName ->
      Ledger.MultiHostName dnsName

  anchorToLedgerPoolMetadata :: GYAnchor -> Ledger.PoolMetadata
  anchorToLedgerPoolMetadata GYAnchor {..} =
    Ledger.PoolMetadata
      { Ledger.pmUrl = urlToLedger anchorUrl
      , Ledger.pmHash = byteArrayFromByteString $ anchorDataHashToByteString anchorDataHash
      }
  ms = maybeToStrictMaybe

poolParamsFromLedger :: Ledger.StakePoolParams era -> GYPoolParams
poolParamsFromLedger Ledger.StakePoolParams {..} =
  GYPoolParams
    { poolId = keyHashFromLedger sppId
    , poolVrf = vrfVerKeyHashFromLedger sppVrf
    , poolPledge = fromIntegral sppPledge
    , poolCost = fromIntegral sppCost
    , poolMargin = sppMargin
    , poolRewardAccount = stakeAddressFromApi $ Api.StakeAddress nw sc
    , poolOwners = Set.map keyHashFromLedger sppOwners
    , poolRelays = toList $ relayFromLedger <$> sppRelays
    , poolMetadata = sm $ anchorFromLedgerPoolMetadata <$> sppMetadata
    }
 where
  relayFromLedger :: Ledger.StakePoolRelay -> GYStakePoolRelay
  relayFromLedger = \case
    Ledger.SingleHostAddr port ipv4 ipv6 ->
      GYSingleHostAddr (sm port) (unIPv4 <$> sm ipv4) (unIPv6 <$> sm ipv6)
    Ledger.SingleHostName port dnsName ->
      GYSingleHostName (sm port) dnsName
    Ledger.MultiHostName dnsName ->
      GYMultiHostName dnsName

  sm = strictMaybeToMaybe

  anchorFromLedgerPoolMetadata :: Ledger.PoolMetadata -> GYAnchor
  anchorFromLedgerPoolMetadata Ledger.PoolMetadata {..} =
    GYAnchor
      { anchorUrl = urlFromLedger pmUrl
      , anchorDataHash = fromMaybe (error "GeniusYield.Types.Pool.anchorFromLedgerPoolMetadata: Invalid metadata hash") (anchorDataHashFromByteString $ byteArrayToByteString pmHash)
      }
  Ledger.RewardAccount nw sc = sppAccountAddress
