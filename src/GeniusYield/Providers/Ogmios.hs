{-# LANGUAGE AllowAmbiguousTypes #-}

{- |
Module      : GeniusYield.Providers.Ogmios
Description : Ogmios provider for remote node connection.
Copyright   : (c) 2025 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Providers.Ogmios (
  OgmiosApiEnv,
  newOgmiosApiEnv,
  OgmiosProviderException (..),
  ogmiosSubmitTx,
  ogmiosProtocolParameters,
  ogmiosGetSlotOfCurrentBlock,
  ogmiosStakePools,
  ogmiosGovState,
  ogmiosGetDRepsState,
  ogmiosGetDRepState,
  ogmiosStakeAddressInfo,
  ogmiosStartTime,
  ogmiosEraSummaries,
  ogmiosConstitution,
  ogmiosProposals,
  ogmiosProposalsFromJSON,
  ogmiosMempoolTxsWs,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Ledger qualified as Api.L
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger (BoundedRational)
import Cardano.Ledger.Conway qualified as Conway
import Cardano.Ledger.Conway.PParams (
  ConwayPParams (..),
  THKD (..),
 )
import Cardano.Ledger.Core qualified as Ledger
import Cardano.Ledger.HKD (HKD, HKDFunctor (..))
import Cardano.Ledger.Plutus qualified as Ledger
import Cardano.Slotting.Slot qualified as CSlot
import Cardano.Slotting.Time qualified as CTime
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad ((<=<))
import Data.Aeson (Value (Null), object, withArray, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson (fromString)
import Data.Aeson.KeyMap qualified as Aeson (fromList)
import Data.Aeson.Types qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.Char (toLower)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Ratio (denominator, numerator, (%))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import Data.Text.Read qualified as Text
import Data.Time (NominalDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word16, Word32, Word64)
import Deriving.Aeson
import GHC.Generics (C1, D1, Meta (MetaSel), Rep, S1, (:*:))
import GHC.Int (Int64)
import GHC.TypeLits (KnownSymbol, symbolVal)
import GeniusYield.Imports
import GeniusYield.Providers.Common (
  GYProviderException (..),
  SubmitTxException (..),
  coinFrom,
  costModelFrom,
  newServantClientEnv,
  parseEraHist,
  rationalFrom,
  requiredFrom,
  versionFrom,
 )
import GeniusYield.Types hiding (poolId)
import Network.WebSockets qualified as WS
import Ouroboros.Consensus.HardFork.History qualified as Ouroboros
import Servant.API (
  JSON,
  Post,
  ReqBody,
  (:>),
  type (:<|>) (..),
 )
import Servant.Client (
  BaseUrl (..),
  ClientEnv,
  ClientError,
  ClientM,
  baseUrl,
  client,
  runClientM,
 )

{- $setup

>>> :set -XOverloadedStrings -XTypeApplications
>>> import qualified Data.Aeson                 as Aeson
-}

newtype OgmiosApiEnv = OgmiosApiEnv ClientEnv

ogmiosToClientEnv :: OgmiosApiEnv -> ClientEnv
ogmiosToClientEnv (OgmiosApiEnv cEnv) = cEnv

{- | Returns a new 'OgmiosApiEnv' given the base url to query from.

>>> env <- newOgmiosApiEnv "http://localhost:1337"
-}
newOgmiosApiEnv :: String -> IO OgmiosApiEnv
newOgmiosApiEnv baseUrl = OgmiosApiEnv <$> newServantClientEnv baseUrl

-- | Exceptions.
data OgmiosProviderException
  = -- | Error from the Ogmios API.
    OgmiosApiError !Text !ClientError
  | -- | Received error response.
    OgmiosErrorResponse !Text !Value
  | -- | The API returned an unexpected number of era summaries.
    OgmiosIncorrectEraHistoryLength ![EraSummary]
  | -- | Unable to deserialise transaction returned by Ogmios.
    OgmiosTransactionDeserialisationError
      -- | Transaction CBOR.
      !String
  | -- | Unable to decode response given by Ogmios under Websocket connection.
    OgmiosWebsocketDecodeError
      -- | Received response.
      !String
  deriving stock (Eq, Show)
  deriving anyclass Exception

{-# INLINEABLE runOgmiosClient #-}
runOgmiosClient :: OgmiosApiEnv -> ClientM a -> IO (Either ClientError a)
runOgmiosClient (OgmiosApiEnv cEnv) c = runClientM c cEnv

{-# INLINEABLE handleOgmiosError #-}
handleOgmiosError :: Text -> Either ClientError (OgmiosResponse a) -> IO a
handleOgmiosError locationInfo =
  either
    (throwIO . OgmiosApiError locationInfo)
    -- `OgmiosResponse` would likely be `Right` as in case of error, we are in `ClientError` case. We need to make use of something like `WithStatus` for `OgmiosErrorResponse` to be actually useful.
    (`reduceOgmiosResponse` (throwIO . OgmiosErrorResponse locationInfo))

{-# INLINEABLE reduceOgmiosResponse #-}
reduceOgmiosResponse :: Applicative f => OgmiosResponse a -> (Value -> f a) -> f a
reduceOgmiosResponse res e = case response res of
  Left err -> e err
  Right a -> pure a

class ToJSONRPC a where
  toMethod :: a -> Text
  toParams :: a -> Maybe Value

instance ToJSONRPC GYTx where
  toMethod = const "submitTransaction"
  toParams tx = Just $ toJSON $ Map.fromList [("transaction" :: Text, Map.fromList [("cbor" :: Text, txToHex tx)])]

newtype OgmiosRequest a = OgmiosRequest a

instance ToJSONRPC a => ToJSON (OgmiosRequest a) where
  toJSON (OgmiosRequest a) =
    object
      [ "jsonrpc" .= ("2.0" :: Text)
      , "method" .= toMethod a
      , "params" .= toParams a
      ]

newtype OgmiosResponse a = OgmiosResponse
  { response :: Either Value a
  }
  deriving stock Show

instance FromJSON a => FromJSON (OgmiosResponse a) where
  parseJSON = withObject "OgmiosResponse" $ \o -> do
    result <- o .: "result"
    case result of
      Null -> OgmiosResponse . Left <$> o .: "error"
      _ -> OgmiosResponse . Right <$> parseJSON result

newtype TxIdResponse = TxIdResponse
  { txid :: GYTxId
  }
  deriving stock (Show, Generic)
  deriving FromJSON via CustomJSON '[FieldLabelModifier '[StripPrefix "tx"]] TxIdResponse

newtype TxSubmissionResponse = TxSubmissionResponse
  { transaction :: TxIdResponse
  }
  deriving stock (Show, Generic)
  deriving anyclass FromJSON

data OgmiosPP = OgmiosPP

instance ToJSONRPC OgmiosPP where
  toMethod = const "queryLedgerState/protocolParameters"
  toParams = const Nothing

data OgmiosTip = OgmiosTip

instance ToJSONRPC OgmiosTip where
  toMethod = const "queryLedgerState/tip"
  toParams = const Nothing

newtype OgmiosTipResponse = OgmiosTipResponse {slot :: GYSlot}
  deriving stock (Show, Generic)
  deriving anyclass FromJSON

data OgmiosStakePools = OgmiosStakePools

instance ToJSONRPC OgmiosStakePools where
  toMethod = const "queryLedgerState/stakePools"
  toParams = const Nothing

type OgmiosStakePoolsResponse = Map GYStakePoolIdBech32 Value

instance ToJSONRPC (Set.Set (GYCredential 'GYKeyRoleDRep)) where
  toMethod = const "queryLedgerState/delegateRepresentatives"
  toParams creds =
    let (scriptCreds, keyCreds) =
          Set.foldl'
            ( \(!scriptCredsAcc, !keyCredsAcc) -> \case
                GYCredentialByKey kh -> (scriptCredsAcc, kh : keyCredsAcc)
                GYCredentialByScript sh -> (sh : scriptCredsAcc, keyCredsAcc)
            )
            (mempty, mempty)
            creds
     in Just $ object ["scripts" .= scriptCreds, "keys" .= keyCreds]

newtype AsEpoch = AsEpoch
  { asEpochEpoch :: Natural
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "asEpoch", LowerFirst]] AsEpoch

epochFromOgmios :: AsEpoch -> GYEpochNo
epochFromOgmios asEpoch = asEpoch & asEpochEpoch & fromIntegral & GYEpochNo

data OgmiosMetadata = OgmiosMetadata
  { metadataUrl :: !GYUrl
  , metadataHash :: !GYAnchorDataHash
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "metadata", LowerFirst]] OgmiosMetadata

anchorFromOgmiosMetadata :: OgmiosMetadata -> GYAnchor
anchorFromOgmiosMetadata OgmiosMetadata {..} = GYAnchor metadataUrl metadataHash

data OgmiosDRepStateResponse = OgmiosDRepStateResponse
  { ogDRepStateDeposit :: !AsAda
  , ogDRepStateMandate :: !AsEpoch
  , ogDRepStateCred :: !(GYCredential 'GYKeyRoleDRep)
  , ogDRepStateDelegs :: !(Set (GYCredential 'GYKeyRoleStaking))
  , ogDRepStateAnchor :: !(Maybe OgmiosMetadata)
  }
  deriving stock Show

data OgCredType = OgCredTypeVerificationKey | OgCredTypeScript
  deriving stock (Show, Eq, Ord, Generic)
  deriving FromJSON via CustomJSON '[ConstructorTagModifier '[StripPrefix "OgCredType", LowerFirst]] OgCredType

-- >>> Aeson.eitherDecode @(OgmiosResponse [OgmiosDRepStateResponse]) "{\"jsonrpc\":\"2.0\",\"method\":\"queryLedgerState/delegateRepresentatives\",\"result\":[{\"type\":\"registered\",\"from\":\"verificationKey\",\"id\":\"03ccae794affbe27a5f5f74da6266002db11daa6ae446aea783b972d\",\"mandate\":{\"epoch\":214},\"deposit\":{\"ada\":{\"lovelace\":500000000}},\"stake\":{\"ada\":{\"lovelace\":36452103822}},\"delegators\":[{\"from\":\"verificationKey\",\"credential\":\"053560b718fc0983281ac64fd56449b744a38b067bfccee6a4a2f403\"},{\"from\":\"verificationKey\",\"credential\":\"5a3f8c1b91adc65e2faf7fee12dcd9fce630703f99a09df6a331b9ea\"},{\"from\":\"verificationKey\",\"credential\":\"7c30635e2d876b90c1d505851683201081e122fd6ac665d0c36c8593\"},{\"from\":\"verificationKey\",\"credential\":\"9e22d4e534f80dfbd5d23ab6f21a53999f0a2e97f83926d56f9ec3eb\"},{\"from\":\"verificationKey\",\"credential\":\"bcac8a19f17801a28c2a352be936018ec96b67c147a5030218810896\"},{\"from\":\"verificationKey\",\"credential\":\"d0f4075a0ab29c0f71c8310f0b3151fbfee6fdc2de910e2f3471455a\"}]}]}"
-- Right (OgmiosResponse {response = Right [OgmiosDRepStateResponse {ogDRepStateDeposit = AsAda {asAdaAda = AsLovelace {asLovelaceLovelace = 500000000}}, ogDRepStateMandate = AsEpoch {asEpochEpoch = 214}, ogDRepStateCred = GYCredentialByKey (GYKeyHash (GYKeyRoleDRep) "03ccae794affbe27a5f5f74da6266002db11daa6ae446aea783b972d"), ogDRepStateDelegs = fromList [GYCredentialByKey (GYKeyHash (GYKeyRoleStaking) "053560b718fc0983281ac64fd56449b744a38b067bfccee6a4a2f403"),GYCredentialByKey (GYKeyHash (GYKeyRoleStaking) "5a3f8c1b91adc65e2faf7fee12dcd9fce630703f99a09df6a331b9ea"),GYCredentialByKey (GYKeyHash (GYKeyRoleStaking) "7c30635e2d876b90c1d505851683201081e122fd6ac665d0c36c8593"),GYCredentialByKey (GYKeyHash (GYKeyRoleStaking) "9e22d4e534f80dfbd5d23ab6f21a53999f0a2e97f83926d56f9ec3eb"),GYCredentialByKey (GYKeyHash (GYKeyRoleStaking) "bcac8a19f17801a28c2a352be936018ec96b67c147a5030218810896"),GYCredentialByKey (GYKeyHash (GYKeyRoleStaking) "d0f4075a0ab29c0f71c8310f0b3151fbfee6fdc2de910e2f3471455a")], ogDRepStateAnchor = Nothing}]})
instance {-# OVERLAPPING #-} FromJSON [OgmiosDRepStateResponse] where
  parseJSON = withArray "[OgmiosDRepStateResponse]" $ \arr -> do
    catMaybes <$> traverse parseDRepStateResponse (toList arr)
   where
    parseDRepStateResponse = withObject "OgmiosDRepStateResponse" $ \o -> do
      drepType :: String <- o .: "type"
      if drepType /= "registered"
        then pure Nothing
        else
          Just <$> do
            ogDRepStateDeposit <- o .: "deposit"
            ogDRepStateMandate <- o .: "mandate"
            credType <- o .: "from"
            ogDRepStateCred <- case credType of
              OgCredTypeVerificationKey -> GYCredentialByKey <$> o .: "id"
              OgCredTypeScript -> GYCredentialByScript <$> o .: "id"
            ogDRepStateDelegs <- do
              delegs <- o .: "delegators"
              Set.fromList
                <$> traverse
                  ( \d -> do
                      delegCredType <- d .: "from"
                      case delegCredType of
                        OgCredTypeVerificationKey -> GYCredentialByKey <$> d .: "credential"
                        OgCredTypeScript -> GYCredentialByScript <$> d .: "credential"
                  )
                  delegs
            ogDRepStateAnchor <- o .:? "metadata"
            pure $ OgmiosDRepStateResponse {..}

instance ToJSONRPC GYStakeAddress where
  toMethod = const "queryLedgerState/rewardAccountSummaries"
  toParams (stakeAddressToCredential -> sc) = Just $ case sc of
    GYCredentialByKey kh -> object ["keys" .= [kh]]
    GYCredentialByScript sh -> object ["scripts" .= [sh]]

newtype PoolId = PoolId
  { poolId :: GYStakePoolIdBech32
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "pool", LowerFirst]] PoolId
data OgmiosStakeAddressInfo = OgmiosStakeAddressInfo
  { stakePool :: Maybe PoolId
  , rewards :: AsAda
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass FromJSON

data OgmiosStartTime = OgmiosStartTime
instance ToJSONRPC OgmiosStartTime where
  toMethod = const "queryNetwork/startTime"
  toParams = const Nothing

data OgmiosEraSummaries = OgmiosEraSummaries
instance ToJSONRPC OgmiosEraSummaries where
  toMethod = const "queryLedgerState/eraSummaries"
  toParams = const Nothing

data OgmiosConstitution = OgmiosConstitution
instance ToJSONRPC OgmiosConstitution where
  toMethod = const "queryLedgerState/constitution"
  toParams = const Nothing

newtype AsHash = AsHash
  { asHashHash :: GYScriptHash
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "asHash", LowerFirst]] AsHash

data OgmiosConstitutionResponse = OgmiosConstitutionResponse
  { metadata :: !OgmiosMetadata
  , guardrails :: !(Maybe AsHash)
  }
  deriving stock (Show, Generic)
  deriving anyclass FromJSON

constitutionFromOgmios :: OgmiosConstitutionResponse -> GYConstitution
constitutionFromOgmios OgmiosConstitutionResponse {..} = GYConstitution {constitutionAnchor = anchorFromOgmiosMetadata metadata, constitutionScript = asHashHash <$> guardrails}

newtype OgmiosProposals = OgmiosProposals (Set GYGovActionId)

instance ToJSONRPC OgmiosProposals where
  toMethod = const "queryLedgerState/governanceProposals"
  toParams (OgmiosProposals proposalsSet) = Just $ object ["proposals" .= Set.map encodeProposal proposalsSet]
   where
    encodeProposal govActionId =
      object ["transaction" .= object ["id" .= gaidTxId govActionId], "index" .= gaidIx govActionId]

data OgmiosProposalResponse = OgmiosProposalResponse
  { oprProposal :: GYGovActionId
  , oprDeposit :: AsAda
  , oprReturnAccount :: GYStakeAddressBech32
  , oprMetadata :: OgmiosMetadata
  , oprAction :: GYGovAction
  , oprSince :: AsEpoch
  , oprUntil :: AsEpoch
  , oprVotes :: [OgmiosVote]
  }

instance FromJSON OgmiosProposalResponse where
  parseJSON = withObject "OgmiosProposalResponse" $ \o -> do
    oprProposal <- do
      oproposal <- o .: "proposal"
      parseGovActionId oproposal
    oprDeposit <- o .: "deposit"
    oprReturnAccount <- o .: "returnAccount"
    oprMetadata <- o .: "metadata"
    oprAction <- do
      obj <- o .: "action"
      parseAction obj
    oprSince <- o .: "since"
    oprUntil <- o .: "until"
    oprVotes <- o .: "votes"
    pure OgmiosProposalResponse {..}
   where
    parseAction :: Aeson.Object -> Aeson.Parser GYGovAction
    parseAction obj = do
      actionType :: Text <- obj .: "type"
      case actionType of
        "information" -> pure InfoAction
        "noConfidence" -> do
          mancestor <- parseAncestor obj
          pure $ NoConfidence mancestor
        "constitution" -> do
          mancestor <- parseAncestor obj
          ogmiosConstitutionResp <- parseJSON @OgmiosConstitutionResponse (Aeson.Object obj)
          pure $ NewConstitution mancestor (constitutionFromOgmios ogmiosConstitutionResp)
        "constitutionalCommittee" -> do
          mancestor <- parseAncestor obj
          removedMembers <- obj .: "members" >>= (.: "removed")
          removedMembersSet :: Set (GYCredential 'GYKeyRoleColdCommittee) <- Set.fromList <$> traverse getCredential removedMembers
          addedMembers <- obj .: "members" >>= (.: "added")
          addedMembersMap :: Map (GYCredential 'GYKeyRoleColdCommittee) GYEpochNo <- Map.fromList <$> traverse (\o -> (,) <$> getCredential o <*> (o .: "mandate" >>= (.: "epoch") <&> GYEpochNo)) addedMembers
          quorum :: OgmiosRational <- obj .: "quorum"
          quorumUnitInterval <- maybe (fail $ "quorum is out of bounds: " <> show quorum) pure $ Ledger.boundRational $ unOgmiosRational quorum
          pure $ UpdateCommittee mancestor removedMembersSet addedMembersMap quorumUnitInterval
        "treasuryWithdrawals" -> do
          withdrawals :: Map GYStakeAddressBech32 AsAda <- obj .: "withdrawals"
          guardrails :: Maybe AsHash <- obj .: "guardrails"
          pure $ TreasuryWithdrawals (Map.mapKeys stakeAddressFromBech32 $ Map.map (asLovelaceLovelace . asAdaAda) withdrawals) (asHashHash <$> guardrails)
        "hardForkInitiation" -> do
          mancestor <- parseAncestor obj
          version <- obj .: "version" >>= parseJSON @ProtocolVersion
          pure $ HardForkInitiation mancestor (protocolVersionFromOgmios version)
        "protocolParametersUpdate" -> do
          mancestor <- parseAncestor obj
          guardrails :: Maybe AsHash <- obj .: "guardrails"
          pparamsUpd :: ProtocolParametersM <- obj .: "parameters"
          pure $ ParameterChange mancestor (Ledger.PParamsUpdate $ pparamsFromOgmios pparamsUpd) (asHashHash <$> guardrails)
        anyOther -> fail $ "Invalid action type: " <> show anyOther
    parseAncestor obj = do
      ancestor <- obj .:? "ancestor"
      case ancestor of
        Nothing -> pure Nothing
        Just a -> do
          ancestorGovActionId <- parseGovActionId a
          pure $ Just ancestorGovActionId
    parseGovActionId :: Aeson.Object -> Aeson.Parser GYGovActionId
    parseGovActionId obj = do
      GYGovActionId
        <$> (obj .: "transaction" >>= (.: "id"))
        <*> (obj .: "index")

data OgmiosVoter = OgmiosVoterCommittee !(GYCredential 'GYKeyRoleHotCommittee) | OgmiosVoterDRep !(GYCredential 'GYKeyRoleDRep) | OgmiosVoterStakePool !GYStakePoolIdBech32

data OgmiosVote = OgmiosVote
  { ovVoter :: !OgmiosVoter
  , ovVote :: !GYVote
  }

instance FromJSON OgmiosVote where
  parseJSON =
    withObject "OgmiosVote" $
      \o -> do
        ovVoter <- do
          issuer <- o .: "issuer"
          voterRole :: Text <- issuer .: "role"
          case voterRole of
            "delegateRepresentative" -> do
              cred <- getCredential issuer
              pure $ OgmiosVoterDRep cred
            "constitutionalCommittee" -> do
              cred <- getCredential issuer
              pure $ OgmiosVoterCommittee cred
            "stakePoolOperator" -> do
              poolId <- issuer .: "id"
              pure $ OgmiosVoterStakePool poolId
            anyOther -> fail $ "Invalid voter role: " <> show anyOther
        voteResult :: Text <- o .: "vote"
        ovVote <- case voteResult of
          "yes" -> pure Yes
          "no" -> pure No
          "abstain" -> pure Abstain
          anyOther -> fail $ "Invalid vote result: " <> show anyOther
        pure OgmiosVote {..}

getCredential :: SingGYKeyRoleI kr => Aeson.Object -> Aeson.Parser (GYCredential kr)
getCredential o = do
  credType <- o .: "from"
  case credType of
    OgCredTypeVerificationKey -> GYCredentialByKey <$> o .: "id"
    OgCredTypeScript -> GYCredentialByScript <$> o .: "id"

govActionStateFromOgmiosProposalResponse :: OgmiosProposalResponse -> GYGovActionState
govActionStateFromOgmiosProposalResponse OgmiosProposalResponse {..} =
  let (gasStakePoolVotes, gasDRepVotes, gasCommitteeVotes) =
        foldl'
          ( \(!accGasStakePoolVotes, !accGasDRepVotes, !accGasCommitteeVotes) OgmiosVote {..} ->
              case ovVoter of
                OgmiosVoterCommittee cred -> (accGasStakePoolVotes, accGasDRepVotes, Map.insert cred ovVote accGasCommitteeVotes)
                OgmiosVoterDRep cred -> (accGasStakePoolVotes, Map.insert cred ovVote accGasDRepVotes, accGasCommitteeVotes)
                OgmiosVoterStakePool (stakePoolIdFromBech32 -> poolId) -> (Map.insert poolId ovVote accGasStakePoolVotes, accGasDRepVotes, accGasCommitteeVotes)
          )
          (mempty, mempty, mempty)
          oprVotes
      gasProposalProcedure = GYProposalProcedure {propProcDeposit = oprDeposit & asAdaAda & asLovelaceLovelace, propProcReturnAddr = oprReturnAccount & stakeAddressFromBech32, propProcGovAction = oprAction, propProcAnchor = oprMetadata & anchorFromOgmiosMetadata}
   in GYGovActionState {gasStakePoolVotes = gasStakePoolVotes, gasProposedIn = epochFromOgmios oprSince, gasProposalProcedure = gasProposalProcedure, gasId = oprProposal, gasExpiresAfter = epochFromOgmios oprUntil, gasDRepVotes = gasDRepVotes, gasCommitteeVotes = gasCommitteeVotes}

data OgmiosMempoolAcquire = OgmiosMempoolAcquire
data OgmiosMempoolNextTransaction = OgmiosMempoolNextTransaction
data OgmiosMempoolRelease = OgmiosMempoolRelease
instance ToJSONRPC OgmiosMempoolAcquire where
  toMethod = const "acquireMempool"
  toParams = const Nothing

instance ToJSONRPC OgmiosMempoolNextTransaction where
  toMethod = const "nextTransaction"
  toParams = const (Just $ object ["fields" .= ("all" :: Text)])

instance ToJSONRPC OgmiosMempoolRelease where
  toMethod = const "releaseMempool"
  toParams = const Nothing

data OgmiosMempoolAcquireResponse = OgmiosMempoolAcquireResponse
  { omarAcquired :: !Text
  , omarSlot :: !Natural
  }
  deriving stock (Show, Generic)
  deriving FromJSON via CustomJSON '[FieldLabelModifier '[StripPrefix "omar", LowerFirst]] OgmiosMempoolAcquireResponse

newtype OgmiosMempoolNextTransactionResponse = OgmiosMempoolNextTransactionResponse
  { omntrTransaction :: Maybe OgmiosTransactionDetails
  }
  deriving stock (Show, Generic)
  deriving FromJSON via CustomJSON '[FieldLabelModifier '[StripPrefix "omntr", LowerFirst]] OgmiosMempoolNextTransactionResponse

newtype OgmiosTransactionDetails = OgmiosTransactionDetails
  { otdCbor :: String
  }
  deriving stock (Show, Generic)
  deriving FromJSON via CustomJSON '[FieldLabelModifier '[StripPrefix "otd", LowerFirst]] OgmiosTransactionDetails

newtype OgmiosMempoolReleaseResponse = OgmiosMempoolReleaseResponse
  { omrrReleased :: Text
  }
  deriving stock (Show, Generic)
  deriving FromJSON via CustomJSON '[FieldLabelModifier '[StripPrefix "omrr", LowerFirst]] OgmiosMempoolReleaseResponse

submitTx :: OgmiosRequest GYTx -> ClientM (OgmiosResponse TxSubmissionResponse)
protocolParams :: OgmiosRequest OgmiosPP -> ClientM (OgmiosResponse ProtocolParameters)
tip :: OgmiosRequest OgmiosTip -> ClientM (OgmiosResponse OgmiosTipResponse)
stakePools :: OgmiosRequest OgmiosStakePools -> ClientM (OgmiosResponse OgmiosStakePoolsResponse)
drepState :: OgmiosRequest (Set.Set (GYCredential 'GYKeyRoleDRep)) -> ClientM (OgmiosResponse [OgmiosDRepStateResponse])
stakeAddressInfo :: OgmiosRequest GYStakeAddress -> ClientM (OgmiosResponse [OgmiosStakeAddressInfo])
startTime :: OgmiosRequest OgmiosStartTime -> ClientM (OgmiosResponse GYTime)
eraSummaries :: OgmiosRequest OgmiosEraSummaries -> ClientM (OgmiosResponse [EraSummary])
constitution :: OgmiosRequest OgmiosConstitution -> ClientM (OgmiosResponse OgmiosConstitutionResponse)
proposals :: OgmiosRequest OgmiosProposals -> ClientM (OgmiosResponse [OgmiosProposalResponse])

-- mempoolAcquire :: OgmiosRequest OgmiosMempoolAcquire -> ClientM (OgmiosResponse OgmiosMempoolAcquireResponse)
-- mempoolNextTransaction :: OgmiosRequest OgmiosMempoolNextTransaction -> ClientM (OgmiosResponse OgmiosMempoolNextTransactionResponse)
-- mempoolRelease :: OgmiosRequest OgmiosMempoolRelease -> ClientM (OgmiosResponse OgmiosMempoolReleaseResponse)

type OgmiosApi =
  ReqBody '[JSON] (OgmiosRequest GYTx) :> Post '[JSON] (OgmiosResponse TxSubmissionResponse)
    :<|> ReqBody '[JSON] (OgmiosRequest OgmiosPP) :> Post '[JSON] (OgmiosResponse ProtocolParameters)
    :<|> ReqBody '[JSON] (OgmiosRequest OgmiosTip) :> Post '[JSON] (OgmiosResponse OgmiosTipResponse)
    :<|> ReqBody '[JSON] (OgmiosRequest OgmiosStakePools) :> Post '[JSON] (OgmiosResponse OgmiosStakePoolsResponse)
    :<|> ReqBody '[JSON] (OgmiosRequest (Set.Set (GYCredential 'GYKeyRoleDRep))) :> Post '[JSON] (OgmiosResponse [OgmiosDRepStateResponse])
    :<|> ReqBody '[JSON] (OgmiosRequest GYStakeAddress) :> Post '[JSON] (OgmiosResponse [OgmiosStakeAddressInfo])
    :<|> ReqBody '[JSON] (OgmiosRequest OgmiosStartTime) :> Post '[JSON] (OgmiosResponse GYTime)
    :<|> ReqBody '[JSON] (OgmiosRequest OgmiosEraSummaries) :> Post '[JSON] (OgmiosResponse [EraSummary])
    :<|> ReqBody '[JSON] (OgmiosRequest OgmiosConstitution) :> Post '[JSON] (OgmiosResponse OgmiosConstitutionResponse)
    :<|> ReqBody '[JSON] (OgmiosRequest OgmiosProposals) :> Post '[JSON] (OgmiosResponse [OgmiosProposalResponse])

-- :<|> ReqBody '[JSON] (OgmiosRequest OgmiosMempoolAcquire) :> Post '[JSON] (OgmiosResponse OgmiosMempoolAcquireResponse)
-- :<|> ReqBody '[JSON] (OgmiosRequest OgmiosMempoolNextTransaction) :> Post '[JSON] (OgmiosResponse OgmiosMempoolNextTransactionResponse)
-- :<|> ReqBody '[JSON] (OgmiosRequest OgmiosMempoolRelease) :> Post '[JSON] (OgmiosResponse OgmiosMempoolReleaseResponse)

submitTx
  :<|> protocolParams
  :<|> tip
  :<|> stakePools
  :<|> drepState
  :<|> stakeAddressInfo
  :<|> startTime
  :<|> eraSummaries
  :<|> constitution
  :<|> proposals =
    -- :<|> mempoolAcquire
    -- :<|> mempoolNextTransaction
    -- :<|> mempoolRelease =
    client @OgmiosApi Proxy

-- | Submit a transaction to the node via Ogmios.
ogmiosSubmitTx :: OgmiosApiEnv -> GYSubmitTx
ogmiosSubmitTx env tx = do
  TxSubmissionResponse (TxIdResponse txId) <-
    handleOgmiosSubmitError
      <=< runOgmiosClient env
      $ submitTx (OgmiosRequest tx)
  pure txId
 where
  handleOgmiosSubmitError = either submitE (`reduceOgmiosResponse` submitE)
  submitE :: Show a => a -> IO b
  submitE = throwIO . SubmitTxException . Text.pack . show

-- Most of the types for protocol parameters and era summaries follow those of Maestro's Haskell SDK (Apache-2.0), <https://github.com/maestro-org/haskell-sdk>.

-- | A rational number. In JSON, it is a string with the numerator and the denominator, such as @"1/3"@.
newtype OgmiosRational = OgmiosRational {unOgmiosRational :: Rational}
  deriving stock Eq

instance Show OgmiosRational where
  show (OgmiosRational r) = show (numerator r) <> "/" <> show (denominator r)

instance ToJSON OgmiosRational where
  toJSON = Aeson.toJSON . show

instance FromJSON OgmiosRational where
  parseJSON = Aeson.withText "OgmiosRational" $ \t -> either fail (pure . OgmiosRational) $ do
    (num, rest) <- Text.signed Text.decimal t
    (den, end) <- maybe (Left "expected \"/\" after the numerator") Text.decimal $ Text.stripPrefix "/" rest
    unless (Text.null end) $ Left "unexpected characters after the denominator"
    when (den == 0) $ Left "the denominator is zero"
    pure $ num % den

newtype AsLovelace = AsLovelace
  { asLovelaceLovelace :: Natural
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "asLovelace", LowerFirst]] AsLovelace

newtype AsAda = AsAda
  { asAdaAda :: AsLovelace
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "asAda", LowerFirst]] AsAda

newtype AsBytes = AsBytes
  { asBytesBytes :: Natural
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "asBytes", LowerFirst]] AsBytes

data ProtocolVersion = ProtocolVersion
  { protocolVersionMajor :: !Natural
  , protocolVersionMinor :: !Natural
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "protocolVersion", LowerFirst]] ProtocolVersion

data MemoryCpuWith a = MemoryCpuWith
  { memoryCpuWithMemory :: !a
  , memoryCpuWithCpu :: !a
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "memoryCpuWith", LowerFirst]] (MemoryCpuWith a)

data MinFeeReferenceScripts = MinFeeReferenceScripts
  { minFeeReferenceScriptsBase :: !Rational
  , minFeeReferenceScriptsMultiplier :: !Rational
  , minFeeReferenceScriptsRange :: !Natural
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "minFeeReferenceScripts", LowerFirst]] MinFeeReferenceScripts

newtype ProtocolParametersUpdateStakePool = ProtocolParametersUpdateStakePool
  { ppUpdateStakePoolSecurity :: OgmiosRational
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "ppUpdateStakePool", LowerFirst]] ProtocolParametersUpdateStakePool

newtype EpochSlotLength = EpochSlotLength
  { epochSlotLengthMilliseconds :: NominalDiffTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "epochSlotLength", LowerFirst]] EpochSlotLength

newtype EraBoundTime = EraBoundTime
  { eraBoundTimeSeconds :: NominalDiffTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "eraBoundTime", LowerFirst]] EraBoundTime

data EraBound = EraBound
  { eraBoundEpoch :: !Word64
  , eraBoundSlot :: !Word64
  , eraBoundTime :: !EraBoundTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "eraBound", LowerFirst]] EraBound

data ProtocolParametersUpdateDRep = ProtocolParametersUpdateDRep
  { ppUpdateDrepEconomic :: !OgmiosRational
  , ppUpdateDrepGovernance :: !OgmiosRational
  , ppUpdateDrepNetwork :: !OgmiosRational
  , ppUpdateDrepTechnical :: !OgmiosRational
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "ppUpdateDrep", LowerFirst]] ProtocolParametersUpdateDRep

-- | DRep voting thresholds.
data DRepVotingThresholds = DRepVotingThresholds
  { drepVotingThresholdsConstitution :: !OgmiosRational
  , drepVotingThresholdsConstitutionalCommittee :: !ConstitutionalCommittee
  , drepVotingThresholdsHardForkInitiation :: !OgmiosRational
  , drepVotingThresholdsNoConfidence :: !OgmiosRational
  , drepVotingThresholdsProtocolParametersUpdate :: !ProtocolParametersUpdateDRep
  , drepVotingThresholdsTreasuryWithdrawals :: !OgmiosRational
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "drepVotingThresholds", LowerFirst]] DRepVotingThresholds

data ConstitutionalCommittee = ConstitutionalCommittee
  { constitutionalCommitteeDefault :: !OgmiosRational
  , constitutionalCommitteeStateOfNoConfidence :: !OgmiosRational
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "constitutionalCommittee", LowerFirst]] ConstitutionalCommittee

-- | Stake pool voting thresholds.
data StakePoolVotingThresholds = StakePoolVotingThresholds
  { stakePoolVotingThresholdsConstitutionalCommittee :: !ConstitutionalCommittee
  , stakePoolVotingThresholdsHardForkInitiation :: !OgmiosRational
  , stakePoolVotingThresholdsNoConfidence :: !OgmiosRational
  , stakePoolVotingThresholdsProtocolParametersUpdate :: !ProtocolParametersUpdateStakePool
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "stakePoolVotingThresholds", LowerFirst]] StakePoolVotingThresholds

-- | A proposal to update the parameters may have the cost models of some versions only.
data CostModels = CostModels
  { costModelsPlutusV1 :: !(Maybe [Int64])
  , costModelsPlutusV2 :: !(Maybe [Int64])
  , costModelsPlutusV3 :: !(Maybe [Int64])
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "costModels", Rename "PlutusV1" "plutus:v1", Rename "PlutusV2" "plutus:v2", Rename "PlutusV3" "plutus:v3"]] CostModels

-- | Protocol parameters.
data ProtocolParametersHKD f = ProtocolParameters
  { protocolParametersCollateralPercentage :: !(HKD f Natural)
  , protocolParametersConstitutionalCommitteeMaxTermLength :: !(HKD f Natural)
  , protocolParametersConstitutionalCommitteeMinSize :: !(HKD f Natural)
  , protocolParametersDelegateRepresentativeDeposit :: !(HKD f AsAda)
  , protocolParametersDelegateRepresentativeMaxIdleTime :: !(HKD f Natural)
  , protocolParametersDelegateRepresentativeVotingThresholds :: !(HKD f DRepVotingThresholds)
  , protocolParametersDesiredNumberOfStakePools :: !(HKD f Natural)
  , protocolParametersGovernanceActionDeposit :: !(HKD f AsAda)
  , protocolParametersGovernanceActionLifetime :: !(HKD f Natural)
  , protocolParametersMaxBlockBodySize :: !(HKD f AsBytes)
  , protocolParametersMaxBlockHeaderSize :: !(HKD f AsBytes)
  , protocolParametersMaxCollateralInputs :: !(HKD f Natural)
  , protocolParametersMaxExecutionUnitsPerBlock :: !(HKD f (MemoryCpuWith Natural))
  , protocolParametersMaxExecutionUnitsPerTransaction :: !(HKD f (MemoryCpuWith Natural))
  , protocolParametersMaxReferenceScriptsSize :: !(HKD f AsBytes)
  , protocolParametersMaxTransactionSize :: !(HKD f AsBytes)
  , protocolParametersMaxValueSize :: !(HKD f AsBytes)
  , protocolParametersMinFeeCoefficient :: !(HKD f Natural)
  , protocolParametersMinFeeConstant :: !(HKD f AsAda)
  , protocolParametersMinFeeReferenceScripts :: !(HKD f MinFeeReferenceScripts)
  , protocolParametersMinStakePoolCost :: !(HKD f AsAda)
  , protocolParametersMinUtxoDepositCoefficient :: !(HKD f Natural)
  , protocolParametersMonetaryExpansion :: !(HKD f OgmiosRational)
  , protocolParametersPlutusCostModels :: !(HKD f CostModels)
  , protocolParametersScriptExecutionPrices :: !(HKD f (MemoryCpuWith OgmiosRational))
  , protocolParametersStakeCredentialDeposit :: !(HKD f AsAda)
  , protocolParametersStakePoolDeposit :: !(HKD f AsAda)
  , protocolParametersStakePoolPledgeInfluence :: !(HKD f OgmiosRational)
  , protocolParametersStakePoolRetirementEpochBound :: !(HKD f Word64)
  , protocolParametersStakePoolVotingThresholds :: !(HKD f StakePoolVotingThresholds)
  , protocolParametersTreasuryExpansion :: !(HKD f OgmiosRational)
  , protocolParametersVersion :: !(HKD f ProtocolVersion)
  }
  deriving stock Generic

type ProtocolParameters = ProtocolParametersHKD Identity

deriving via (CustomJSON '[FieldLabelModifier '[StripPrefix "protocolParameters", LowerFirst]] ProtocolParameters) instance FromJSON ProtocolParameters
deriving instance Eq ProtocolParameters
deriving instance Show ProtocolParameters

type ProtocolParametersM = ProtocolParametersHKD Ledger.StrictMaybe
type ProtocolParametersMJSON = CustomJSON '[FieldLabelModifier '[StripPrefix "protocolParameters", LowerFirst]] ProtocolParametersM

-- | Ogmios leaves out the parameters that a proposal does not change. Aeson has no default for a missing 'Ledger.StrictMaybe', so they are filled in as @null@.
instance FromJSON ProtocolParametersM where
  parseJSON = withObject "ProtocolParametersM" $ \o -> do
    let unchanged = Aeson.fromList [(Aeson.fromString $ uncapitalise $ drop (length @[] "protocolParameters") name, Null) | name <- fieldNames @(Rep ProtocolParametersM)]
    CustomJSON params <- parseJSON @ProtocolParametersMJSON $ Aeson.Object $ o <> unchanged
    pure params
   where
    uncapitalise = \case
      c : cs -> toLower c : cs
      [] -> []

-- | The names of the fields of a record, from its generic representation.
class FieldNames (f :: Type -> Type) where
  fieldNames :: [String]

instance FieldNames f => FieldNames (D1 c f) where
  fieldNames = fieldNames @f

instance FieldNames f => FieldNames (C1 c f) where
  fieldNames = fieldNames @f

instance (FieldNames f, FieldNames g) => FieldNames (f :*: g) where
  fieldNames = fieldNames @f <> fieldNames @g

instance KnownSymbol name => FieldNames (S1 ('MetaSel ('Just name) u s l) f) where
  fieldNames = [symbolVal $ Proxy @name]

deriving instance Eq ProtocolParametersM
deriving instance Show ProtocolParametersM

protocolVersionFromOgmios :: ProtocolVersion -> Ledger.ProtVer
protocolVersionFromOgmios protocolParametersVersion =
  Ledger.ProtVer
    { Ledger.pvMajor = versionFrom "Ogmios" (protocolVersionMajor protocolParametersVersion)
    , Ledger.pvMinor = fromIntegral $ protocolVersionMinor protocolParametersVersion
    }

pparamsFromOgmios :: forall f. HKDFunctor f => ProtocolParametersHKD f -> ConwayPParams f Conway.ConwayEra
pparamsFromOgmios ProtocolParameters {..} =
  ConwayPParams
    { cppTxFeePerByte = THKD $ hkdMap prxy (Api.L.CoinPerByte . coin "cppTxFeePerByte" . (toInteger @Natural)) protocolParametersMinFeeCoefficient
    , cppTxFeeFixed = THKD $ hkdMap prxy (coin "cppTxFeeFixed" . toInteger . asLovelaceLovelace . asAdaAda) protocolParametersMinFeeConstant
    , cppMaxBBSize = THKD $ hkdMap prxy ((fromIntegral @Natural @Word32) . asBytesBytes) protocolParametersMaxBlockBodySize
    , cppMaxTxSize = THKD $ hkdMap prxy ((fromIntegral @Natural @Word32) . asBytesBytes) protocolParametersMaxTransactionSize
    , cppMaxBHSize = THKD $ hkdMap prxy (fromIntegral @Natural @Word16 . asBytesBytes) protocolParametersMaxBlockHeaderSize
    , cppKeyDeposit = THKD $ hkdMap prxy (coin "cppKeyDeposit" . toInteger . asLovelaceLovelace . asAdaAda) protocolParametersStakeCredentialDeposit
    , cppPoolDeposit = THKD $ hkdMap prxy (coin "cppPoolDeposit" . toInteger . asLovelaceLovelace . asAdaAda) protocolParametersStakePoolDeposit
    , cppEMax =
        THKD $
          hkdMap
            prxy
            (Ledger.EpochInterval . fromIntegral @Word64)
            protocolParametersStakePoolRetirementEpochBound
    , cppNOpt = THKD $ hkdMap prxy (fromIntegral @Natural @Word16) protocolParametersDesiredNumberOfStakePools
    , cppA0 = THKD $ hkdMap prxy (rational @Ledger.NonNegativeInterval "cppA0" . unOgmiosRational) protocolParametersStakePoolPledgeInfluence
    , cppRho = THKD $ hkdMap prxy (rational @Ledger.UnitInterval "cppRho" . unOgmiosRational) protocolParametersMonetaryExpansion
    , cppTau = THKD $ hkdMap prxy (rational @Ledger.UnitInterval "cppTau" . unOgmiosRational) protocolParametersTreasuryExpansion
    , cppProtocolVersion = toNoUpdate @f @Ledger.ProtVer $ hkdMap prxy protocolVersionFromOgmios protocolParametersVersion
    , cppMinPoolCost = THKD $ hkdMap prxy (coin "cppMinPoolCost" . toInteger . asLovelaceLovelace . asAdaAda) protocolParametersMinStakePoolCost
    , cppCoinsPerUTxOByte = THKD $ hkdMap prxy (Api.L.CoinPerByte . coin "cppCoinsPerUTxOByte" . toInteger @Natural) protocolParametersMinUtxoDepositCoefficient
    , cppCostModels =
        THKD $
          hkdMap
            prxy
            ( \ppPlutusCostModels ->
                Ledger.mkCostModels $
                  Map.fromList $
                    catMaybes
                      [ costModel Ledger.PlutusV1 <$> costModelsPlutusV1 ppPlutusCostModels
                      , costModel Ledger.PlutusV2 <$> costModelsPlutusV2 ppPlutusCostModels
                      , costModel Ledger.PlutusV3 <$> costModelsPlutusV3 ppPlutusCostModels
                      ]
            )
            protocolParametersPlutusCostModels
    , cppPrices =
        THKD $
          hkdMap
            prxy
            ( \ppScriptExecutionPrices ->
                Ledger.Prices
                  { Ledger.prSteps = rational "price of steps" $ unOgmiosRational $ memoryCpuWithCpu ppScriptExecutionPrices
                  , Ledger.prMem = rational "price of memory" $ unOgmiosRational $ memoryCpuWithMemory ppScriptExecutionPrices
                  }
            )
            protocolParametersScriptExecutionPrices
    , cppMaxTxExUnits =
        THKD $
          hkdMap
            prxy
            ( \ppMaxExecutionUnitsPerTransaction ->
                Ledger.OrdExUnits $
                  Ledger.ExUnits
                    { Ledger.exUnitsSteps =
                        memoryCpuWithCpu ppMaxExecutionUnitsPerTransaction
                    , Ledger.exUnitsMem =
                        memoryCpuWithMemory ppMaxExecutionUnitsPerTransaction
                    }
            )
            protocolParametersMaxExecutionUnitsPerTransaction
    , cppMaxBlockExUnits =
        THKD $
          hkdMap
            prxy
            ( \ppMaxExecutionUnitsPerBlock ->
                Ledger.OrdExUnits $
                  Ledger.ExUnits
                    { Ledger.exUnitsSteps =
                        memoryCpuWithCpu ppMaxExecutionUnitsPerBlock
                    , Ledger.exUnitsMem =
                        memoryCpuWithMemory ppMaxExecutionUnitsPerBlock
                    }
            )
            protocolParametersMaxExecutionUnitsPerBlock
    , cppMaxValSize = THKD $ hkdMap prxy (fromIntegral @Natural @Word32 . asBytesBytes) protocolParametersMaxValueSize
    , cppCollateralPercentage = THKD $ hkdMap prxy (fromIntegral @Natural @Word16) protocolParametersCollateralPercentage
    , cppMaxCollateralInputs = THKD $ hkdMap prxy (fromIntegral @Natural @Word16) protocolParametersMaxCollateralInputs
    , cppPoolVotingThresholds =
        THKD $
          hkdMap
            prxy
            ( \ppStakePoolVotingThresholds ->
                Ledger.PoolVotingThresholds
                  { pvtPPSecurityGroup = rational "pvtPPSecurityGroup" $ unOgmiosRational $ ppUpdateStakePoolSecurity $ stakePoolVotingThresholdsProtocolParametersUpdate ppStakePoolVotingThresholds
                  , pvtMotionNoConfidence = rational "pvtMotionNoConfidence" $ unOgmiosRational $ stakePoolVotingThresholdsNoConfidence ppStakePoolVotingThresholds
                  , pvtHardForkInitiation = rational "pvtHardForkInitiation" $ unOgmiosRational $ stakePoolVotingThresholdsHardForkInitiation ppStakePoolVotingThresholds
                  , pvtCommitteeNormal = rational "pvtCommitteeNormal" $ unOgmiosRational $ constitutionalCommitteeDefault $ stakePoolVotingThresholdsConstitutionalCommittee ppStakePoolVotingThresholds
                  , pvtCommitteeNoConfidence = rational "pvtCommitteeNoConfidence" $ unOgmiosRational $ constitutionalCommitteeStateOfNoConfidence $ stakePoolVotingThresholdsConstitutionalCommittee ppStakePoolVotingThresholds
                  }
            )
            protocolParametersStakePoolVotingThresholds
    , cppDRepVotingThresholds =
        THKD $
          hkdMap
            prxy
            ( \ppDelegateRepresentativeVotingThresholds ->
                Ledger.DRepVotingThresholds
                  { dvtUpdateToConstitution = rational "dvtUpdateToConstitution" $ unOgmiosRational $ drepVotingThresholdsConstitution ppDelegateRepresentativeVotingThresholds
                  , dvtTreasuryWithdrawal = rational "dvtTreasuryWithdrawal" $ unOgmiosRational $ drepVotingThresholdsTreasuryWithdrawals ppDelegateRepresentativeVotingThresholds
                  , dvtPPTechnicalGroup = rational "dvtPPTechnicalGroup" $ unOgmiosRational $ ppUpdateDrepTechnical $ drepVotingThresholdsProtocolParametersUpdate ppDelegateRepresentativeVotingThresholds
                  , dvtPPNetworkGroup = rational "dvtPPNetworkGroup" $ unOgmiosRational $ ppUpdateDrepNetwork $ drepVotingThresholdsProtocolParametersUpdate ppDelegateRepresentativeVotingThresholds
                  , dvtPPGovGroup = rational "dvtPPGovGroup" $ unOgmiosRational $ ppUpdateDrepGovernance $ drepVotingThresholdsProtocolParametersUpdate ppDelegateRepresentativeVotingThresholds
                  , dvtPPEconomicGroup = rational "dvtPPEconomicGroup" $ unOgmiosRational $ ppUpdateDrepEconomic $ drepVotingThresholdsProtocolParametersUpdate ppDelegateRepresentativeVotingThresholds
                  , dvtMotionNoConfidence = rational "dvtMotionNoConfidence" $ unOgmiosRational $ drepVotingThresholdsNoConfidence ppDelegateRepresentativeVotingThresholds
                  , dvtHardForkInitiation = rational "dvtHardForkInitiation" $ unOgmiosRational $ drepVotingThresholdsHardForkInitiation ppDelegateRepresentativeVotingThresholds
                  , dvtCommitteeNormal = rational "dvtCommitteeNormal" $ unOgmiosRational $ constitutionalCommitteeDefault $ drepVotingThresholdsConstitutionalCommittee ppDelegateRepresentativeVotingThresholds
                  , dvtCommitteeNoConfidence = rational "dvtCommitteeNoConfidence" $ unOgmiosRational $ constitutionalCommitteeStateOfNoConfidence $ drepVotingThresholdsConstitutionalCommittee ppDelegateRepresentativeVotingThresholds
                  }
            )
            protocolParametersDelegateRepresentativeVotingThresholds
    , cppCommitteeMinSize = THKD $ hkdMap prxy (fromIntegral @Natural @Word16) protocolParametersConstitutionalCommitteeMinSize
    , cppCommitteeMaxTermLength = THKD $ hkdMap prxy (Ledger.EpochInterval . fromIntegral @Natural) protocolParametersConstitutionalCommitteeMaxTermLength
    , cppGovActionLifetime = THKD $ hkdMap prxy (Ledger.EpochInterval . fromIntegral @Natural) protocolParametersGovernanceActionLifetime
    , cppGovActionDeposit = THKD $ hkdMap prxy (coin "cppGovActionDeposit" . fromIntegral . asLovelaceLovelace . asAdaAda) protocolParametersGovernanceActionDeposit
    , cppDRepDeposit = THKD $ hkdMap prxy (coin "cppDRepDeposit" . fromIntegral . asLovelaceLovelace . asAdaAda) protocolParametersDelegateRepresentativeDeposit
    , cppDRepActivity = THKD $ hkdMap prxy (Ledger.EpochInterval . fromIntegral @Natural) protocolParametersDelegateRepresentativeMaxIdleTime
    , cppMinFeeRefScriptCostPerByte = THKD $ hkdMap prxy (rational @Ledger.NonNegativeInterval "cppMinFeeRefScriptCostPerByte" . minFeeReferenceScriptsBase) protocolParametersMinFeeReferenceScripts
    }
 where
  prxy = Proxy @f
  rational :: Ledger.BoundedRational r => Text -> Rational -> r
  rational = rationalFrom "Ogmios"
  coin = coinFrom "Ogmios"
  costModel = costModelFrom "Ogmios"

-- | Fetch protocol parameters.
ogmiosProtocolParameters :: OgmiosApiEnv -> IO ApiProtocolParameters
ogmiosProtocolParameters env = do
  ogmiosPParams <-
    handleOgmiosError fn
      <=< runOgmiosClient env
      $ protocolParams (OgmiosRequest OgmiosPP)
  fmap ConwayProtocolParameters $ evaluate $ force $ Ledger.PParams $ pparamsFromOgmios ogmiosPParams
 where
  fn = "ogmiosProtocolParameters"

-- | Get slot of current block.
ogmiosGetSlotOfCurrentBlock :: OgmiosApiEnv -> IO GYSlot
ogmiosGetSlotOfCurrentBlock env = do
  OgmiosTipResponse s <-
    handleOgmiosError fn
      <=< runOgmiosClient env
      $ tip (OgmiosRequest OgmiosTip)
  pure s
 where
  fn = "ogmiosGetSlotOfCurrentBlock"

ogmiosStakePools :: OgmiosApiEnv -> IO (Set.Set (Api.Hash Api.StakePoolKey))
ogmiosStakePools env = do
  sps <- handleOgmiosError fn <=< runOgmiosClient env $ stakePools (OgmiosRequest OgmiosStakePools)
  pure $ Set.map (stakePoolIdToApi . stakePoolIdFromBech32) $ Map.keysSet sps
 where
  fn = "ogmiosStakePools"

ogmiosGovState :: OgmiosApiEnv -> IO (Maybe GYGovState)
ogmiosGovState _env = throwIO $ GYProviderUnsupportedOperation "Ogmios" "fetching the governance state"

ogmiosGetDRepsState :: OgmiosApiEnv -> Set.Set (GYCredential 'GYKeyRoleDRep) -> IO (Map.Map (GYCredential 'GYKeyRoleDRep) (Maybe GYDRepState))
ogmiosGetDRepsState env dreps = do
  drepStates <- handleOgmiosError fn <=< runOgmiosClient env $ drepState (OgmiosRequest dreps)
  let foundStates =
        Map.fromList $
          map
            ( \s ->
                ( ogDRepStateCred s
                , Just $
                    GYDRepState
                      { drepExpiry = ogDRepStateMandate s & epochFromOgmios
                      , drepAnchor =
                          let man = ogDRepStateAnchor s
                           in man >>= \an -> Just $ anchorFromOgmiosMetadata an
                      , drepDeposit = ogDRepStateDeposit s & asAdaAda & asLovelaceLovelace
                      , drepDelegs = ogDRepStateDelegs s
                      }
                )
            )
            drepStates
      filteredFoundStates = Map.restrictKeys foundStates dreps
  pure $ Set.foldl' (\mapAcc drep -> if Map.member drep mapAcc then mapAcc else Map.insert drep Nothing mapAcc) filteredFoundStates dreps
 where
  fn = "ogmiosGetDRepsState"

ogmiosGetDRepState :: OgmiosApiEnv -> GYCredential 'GYKeyRoleDRep -> IO (Maybe GYDRepState)
ogmiosGetDRepState env drep = do
  drepStates <- ogmiosGetDRepsState env $ Set.singleton drep
  pure $ join $ Map.lookup drep drepStates

ogmiosStakeAddressInfo :: OgmiosApiEnv -> GYStakeAddress -> IO (Maybe GYStakeAddressInfo)
ogmiosStakeAddressInfo env addr = do
  stakeAddressInfos <- handleOgmiosError fn <=< runOgmiosClient env $ stakeAddressInfo (OgmiosRequest addr)
  pure $ listToMaybe $ map (\OgmiosStakeAddressInfo {..} -> GYStakeAddressInfo {gyStakeAddressInfoDelegatedPool = stakePool <&> stakePoolIdFromBech32 . poolId, gyStakeAddressInfoAvailableRewards = asAdaAda rewards & asLovelaceLovelace}) stakeAddressInfos
 where
  fn = "ogmiosStakeAddressInfo"

ogmiosStartTime :: OgmiosApiEnv -> IO CTime.SystemStart
ogmiosStartTime env = do
  gytime <- handleOgmiosError fn <=< runOgmiosClient env $ startTime (OgmiosRequest OgmiosStartTime)
  pure $ CTime.SystemStart $ posixSecondsToUTCTime $ timeToPOSIX gytime
 where
  fn = "ogmiosStartTime"

data EraParameters = EraParameters
  { eraParametersEpochLength :: !Word64
  , eraParametersSlotLength :: !EpochSlotLength
  , eraParametersSafeZone :: !(Maybe Word64)
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "eraParameters", LowerFirst]] EraParameters

data EraSummary = EraSummary
  { eraSummaryStart :: !EraBound
  -- ^ Start of this era.
  , eraSummaryEnd :: !(Maybe EraBound)
  -- ^ End of this era.
  , eraSummaryParameters :: !EraParameters
  -- ^ Parameters of this era.
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via CustomJSON '[FieldLabelModifier '[StripPrefix "eraSummary", LowerFirst]] EraSummary

ogmiosEraSummaries :: OgmiosApiEnv -> IO Api.EraHistory
ogmiosEraSummaries env = do
  eraSumms <- handleOgmiosError fn <=< runOgmiosClient env $ eraSummaries (OgmiosRequest OgmiosEraSummaries)
  mapM_ (evaluate . mkEra) eraSumms
  maybe (throwIO $ OgmiosIncorrectEraHistoryLength eraSumms) pure $ parseEraHist mkEra eraSumms
 where
  mkBound EraBound {eraBoundEpoch, eraBoundSlot, eraBoundTime} =
    Ouroboros.Bound
      { boundTime = CTime.RelativeTime $ eraBoundTimeSeconds eraBoundTime
      , boundSlot = CSlot.SlotNo $ fromIntegral eraBoundSlot
      , boundEpoch = CSlot.EpochNo $ fromIntegral eraBoundEpoch
      , boundNextPerasRound = 0
      }
  mkEraParams EraParameters {eraParametersEpochLength, eraParametersSlotLength, eraParametersSafeZone} =
    Ouroboros.EraParams
      { eraEpochSize = CSlot.EpochSize $ fromIntegral eraParametersEpochLength
      , eraSlotLength = CTime.mkSlotLength $ epochSlotLengthMilliseconds eraParametersSlotLength / 1000
      , eraSafeZone = Ouroboros.StandardSafeZone safeZone
      , eraGenesisWin = fromIntegral safeZone -- TODO: Get it from provider? It is supposed to be 3k/f where k is security parameter (at present 2160) and f is active slot coefficient. Usually ledger set the safe zone size such that it guarantees at least k blocks...
      , eraPerasRoundLength = Ouroboros.NoPerasEnabled
      }
   where
    safeZone = requiredFrom "Ogmios" "safe zone of an era" eraParametersSafeZone
  mkEra EraSummary {eraSummaryStart, eraSummaryEnd, eraSummaryParameters} =
    Ouroboros.EraSummary
      { eraStart = mkBound eraSummaryStart
      , eraEnd = maybe Ouroboros.EraUnbounded (Ouroboros.EraEnd . mkBound) eraSummaryEnd
      , eraParams = mkEraParams eraSummaryParameters
      }
  fn = "ogmiosEraSummaries"

ogmiosConstitution :: OgmiosApiEnv -> IO GYConstitution
ogmiosConstitution env = do
  ogmiosConstitutionResp <- handleOgmiosError fn <=< runOgmiosClient env $ constitution (OgmiosRequest OgmiosConstitution)
  pure $ constitutionFromOgmios ogmiosConstitutionResp
 where
  fn = "ogmiosConstitution"

ogmiosProposals :: OgmiosApiEnv -> Set GYGovActionId -> IO (Seq.Seq GYGovActionState)
ogmiosProposals env actionIds = do
  proposalsResp <- handleOgmiosError fn <=< runOgmiosClient env $ proposals (OgmiosRequest $ OgmiosProposals actionIds)
  Seq.fromList <$> traverse (evaluate . govActionStateFromOgmiosProposalResponse) proposalsResp
 where
  fn = "ogmiosProposals"

-- | Read the proposals from the @result@ of an answer to @queryLedgerState/governanceProposals@.
ogmiosProposalsFromJSON :: Value -> Either String [GYGovActionState]
ogmiosProposalsFromJSON = fmap (map govActionStateFromOgmiosProposalResponse) . Aeson.parseEither parseJSON

processWSResponse :: FromJSON a => Text -> Text -> IO a
processWSResponse fn msg = do
  case Aeson.eitherDecode (BSL.fromStrict $ TE.encodeUtf8 msg) of
    Left err -> throwIO . OgmiosWebsocketDecodeError $ err
    Right (ogresponse :: OgmiosResponse a) -> ogresponse `reduceOgmiosResponse` (throwIO . OgmiosErrorResponse fn)

ogmiosMempoolTxsWs :: OgmiosApiEnv -> IO [GYTx]
ogmiosMempoolTxsWs (baseUrl . ogmiosToClientEnv -> BaseUrl {..}) = WS.runClient baseUrlHost baseUrlPort baseUrlPath $ \conn -> do
  rpc conn $ OgmiosRequest OgmiosMempoolAcquire
  msgAcq <- WS.receiveData conn
  void $ processWSResponse @OgmiosMempoolAcquireResponse fn msgAcq
  txs <- go conn []
  rpc conn $ OgmiosRequest OgmiosMempoolRelease
  msgRel <- WS.receiveData conn
  void $ processWSResponse @OgmiosMempoolReleaseResponse fn msgRel
  pure txs
 where
  rpc :: ToJSONRPC a => WS.Connection -> OgmiosRequest a -> IO ()
  rpc conn toSend = do
    WS.sendTextData conn $ TE.decodeUtf8 $ BSL.toStrict $ Aeson.encode toSend
  go conn acc = do
    rpc conn $ OgmiosRequest OgmiosMempoolNextTransaction
    msg <- WS.receiveData conn
    OgmiosMempoolNextTransactionResponse {omntrTransaction} <- processWSResponse @OgmiosMempoolNextTransactionResponse fn msg
    case omntrTransaction of
      Nothing -> pure $ reverse acc
      Just OgmiosTransactionDetails {otdCbor} -> case txFromHex otdCbor of
        Nothing -> throwIO $ OgmiosTransactionDeserialisationError otdCbor
        Just tx -> go conn (tx : acc)
  fn = "ogmiosMempoolTxs"

-- For some reason, it doesn't work this way.
-- ogmiosMempoolTxs :: OgmiosApiEnv -> IO [GYTx]
-- ogmiosMempoolTxs env = do
--   _ <-
--     handleOgmiosError fn
--       <=< runOgmiosClient env
--       $ mempoolAcquire (OgmiosRequest OgmiosMempoolAcquire)
--   txs <- go []
--   _ <- handleOgmiosError fn <=< runOgmiosClient env $ mempoolRelease (OgmiosRequest OgmiosMempoolRelease)
--   pure txs
--  where
--   fn = "ogmiosMempoolTxs"
--   go acc = do
--     OgmiosMempoolNextTransactionResponse {omntrTransaction} <- handleOgmiosError fn <=< runOgmiosClient env $ mempoolNextTransaction (OgmiosRequest OgmiosMempoolNextTransaction)
--     case omntrTransaction of
--       Nothing -> pure $ reverse acc
--       Just OgmiosTransactionDetails {otdCbor} -> case txFromHex otdCbor of
--         Nothing -> throwIO $ OgmiosTransactionDeserialisationError otdCbor
--         Just tx -> go (tx : acc)
