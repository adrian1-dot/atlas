{- |
Module      : GeniusYield.Types.Governance
Copyright   : (c) 2025 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Types.Governance (
  GYVote (..),
  voteFromLedger,
  voteToLedger,
  voteFromPlutus,
  voteToPlutus,
  GYVoter (..),
  voterFromLedger,
  voterToLedger,
  GYGovActionId (..),
  govActionIdFromLedger,
  govActionIdToLedger,
  govActionIdFromPlutus,
  govActionIdToPlutus,
  GYVotingProcedure (..),
  votingProcedureFromLedger,
  votingProcedureToLedger,
  GYVotingProcedures,
  votingProceduresFromLedger,
  votingProceduresToLedger,
  combineVotingProcedures,
  GYTxVotingProcedures,
  combineTxVotingProcedures,
  GYProposalProcedurePB (..),
  GYProposalProcedure (..),
  completeProposalProcedure,
  propProcToLedger,
  propProcToDijkstraLedger,
  propProcFromLedger,
  GYConstitution (..),
  constitutionToLedger,
  constitutionFromLedger,
  GYGovAction (..),
  govActionToLedger,
  govActionFromLedger,
  GYGovActionState (..),
  govActionStateToLedger,
  govActionStateFromLedger,
  govActionStateFromDijkstraLedger,
  GYGovState (..),
  govStateFromLedger,
  govStateFromDijkstraLedger,
  GYProposals (..),
  proposalsFromLedger,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Ledger (maybeToStrictMaybe, strictMaybeToMaybe)
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Ledger.Conway qualified as Conway
import Cardano.Ledger.Conway.Governance qualified as Conway
import Cardano.Ledger.Core qualified as Ledger (downgradePParams, downgradePParamsUpdate, upgradePParamsUpdate)
import Cardano.Ledger.State qualified as Ledger (FuturePParams (..))
import Control.Lens ((^.))
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.=))
import Data.Bits (toIntegralSized)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Word (Word16)
import GeniusYield.Imports (Generic, Map, Natural, Set, (&))
import GeniusYield.Types.Address (GYStakeAddress, stakeAddressFromLedger, stakeAddressToLedger)
import GeniusYield.Types.Anchor
import GeniusYield.Types.BuildWitness
import GeniusYield.Types.Credential (GYCredential, credentialFromLedger, credentialToLedger)
import GeniusYield.Types.Epoch (GYEpochNo, epochNoFromLedger, epochNoToLedger)
import GeniusYield.Types.KeyHash
import GeniusYield.Types.KeyRole (GYKeyRole (..))
import GeniusYield.Types.Ledger (PlutusToCardanoError (..))
import GeniusYield.Types.Reexpose (ProtVer, UnitInterval)
import GeniusYield.Types.Script (GYScriptHash, scriptHashFromLedger, scriptHashToLedger)
import GeniusYield.Types.Tx (GYTxId, txIdFromApi, txIdToApi)
import PlutusLedgerApi.V3 qualified as PlutusV3
import PlutusTx.Builtins qualified as PlutusTx

-- | Vote on a governance proposal.
data GYVote = Yes | No | Abstain
  deriving (Eq, Show, Ord, Enum, Bounded, Generic)

instance FromJSON GYVote where
  parseJSON = withText "GYVote" $ \case
    "yes" -> pure Yes
    "no" -> pure No
    "abstain" -> pure Abstain
    other -> fail $ "unknown vote: " <> Text.unpack other

instance ToJSON GYVote where
  toJSON Yes = "yes"
  toJSON No = "no"
  toJSON Abstain = "abstain"

voteToPlutus :: GYVote -> PlutusV3.Vote
voteToPlutus Yes = PlutusV3.VoteYes
voteToPlutus No = PlutusV3.VoteNo
voteToPlutus Abstain = PlutusV3.Abstain

voteFromPlutus :: PlutusV3.Vote -> GYVote
voteFromPlutus PlutusV3.VoteYes = Yes
voteFromPlutus PlutusV3.VoteNo = No
voteFromPlutus PlutusV3.Abstain = Abstain

voteToLedger :: GYVote -> Ledger.Vote
voteToLedger Yes = Ledger.VoteYes
voteToLedger No = Ledger.VoteNo
voteToLedger Abstain = Ledger.Abstain

voteFromLedger :: Ledger.Vote -> GYVote
voteFromLedger Ledger.VoteYes = Yes
voteFromLedger Ledger.VoteNo = No
voteFromLedger Ledger.Abstain = Abstain

-- | Voter.
data GYVoter
  = CommitteeVoter !(GYCredential 'GYKeyRoleHotCommittee)
  | DRepVoter !(GYCredential 'GYKeyRoleDRep)
  | StakePoolVoter !(GYKeyHash 'GYKeyRoleStakePool)
  deriving (Eq, Show, Ord)

voterToLedger :: GYVoter -> Ledger.Voter
voterToLedger (CommitteeVoter c) = Ledger.CommitteeVoter (credentialToLedger c)
voterToLedger (DRepVoter c) = Ledger.DRepVoter (credentialToLedger c)
voterToLedger (StakePoolVoter k) = Ledger.StakePoolVoter (keyHashToLedger k)

voterFromLedger :: Ledger.Voter -> GYVoter
voterFromLedger (Ledger.CommitteeVoter c) = CommitteeVoter (credentialFromLedger c)
voterFromLedger (Ledger.DRepVoter c) = DRepVoter (credentialFromLedger c)
voterFromLedger (Ledger.StakePoolVoter k) = StakePoolVoter (keyHashFromLedger k)

data GYGovActionId = GYGovActionId
  {gaidTxId :: !GYTxId, gaidIx :: !Word16}
  deriving (Eq, Show, Ord, Generic)

instance FromJSON GYGovActionId where
  parseJSON = withObject "GYGovActionId" $ \v -> GYGovActionId <$> v .: "txId" <*> v .: "ix"

instance ToJSON GYGovActionId where
  toJSON GYGovActionId {gaidTxId, gaidIx} = object ["txId" .= gaidTxId, "ix" .= gaidIx]

govActionIdFromPlutus :: PlutusV3.GovernanceActionId -> Either PlutusToCardanoError GYGovActionId
govActionIdFromPlutus (PlutusV3.GovernanceActionId (PlutusV3.TxId tid) ix) = GYGovActionId <$> etid <*> eix
 where
  err = Left . UnknownPlutusToCardanoError . ("govActionIdFromPlutus: " <>)
  etid = either (\e -> err $ "invalid transaction ID, error: " <> Text.pack (show e)) (Right . txIdFromApi) $ Api.deserialiseFromRawBytes Api.AsTxId $ PlutusTx.fromBuiltin tid
  eix = maybe (err $ "index out of bounds: " <> Text.pack (show ix)) Right $ toIntegralSized ix

govActionIdToPlutus :: GYGovActionId -> PlutusV3.GovernanceActionId
govActionIdToPlutus (GYGovActionId tid ix) = PlutusV3.GovernanceActionId (PlutusV3.TxId $ PlutusTx.toBuiltin $ Api.serialiseToRawBytes $ txIdToApi tid) (toInteger ix)

govActionIdToLedger :: GYGovActionId -> Ledger.GovActionId
govActionIdToLedger (GYGovActionId txId ix) = Ledger.GovActionId (txIdToApi txId & Api.toShelleyTxId) (Ledger.GovActionIx ix)

govActionIdFromLedger :: Ledger.GovActionId -> GYGovActionId
govActionIdFromLedger (Ledger.GovActionId txId (Ledger.GovActionIx ix)) = GYGovActionId (txIdFromApi (Api.fromShelleyTxId txId)) ix

-- | Voting procedure.
data GYVotingProcedure = GYVotingProcedure
  { vpVote :: !GYVote
  , vpAnchor :: !(Maybe GYAnchor)
  }
  deriving stock (Show, Eq, Ord)

votingProcedureToLedger :: GYVotingProcedure -> Ledger.VotingProcedure era
votingProcedureToLedger (GYVotingProcedure v a) = Ledger.VotingProcedure (voteToLedger v) (maybeToStrictMaybe (anchorToLedger <$> a))

votingProcedureFromLedger :: Ledger.VotingProcedure Conway.ConwayEra -> GYVotingProcedure
votingProcedureFromLedger (Ledger.VotingProcedure v a) = GYVotingProcedure (voteFromLedger v) (strictMaybeToMaybe (anchorFromLedger <$> a))

type GYVotingProcedures = Map GYVoter (Map GYGovActionId GYVotingProcedure)

votingProceduresToLedger :: GYVotingProcedures -> Ledger.VotingProcedures era
votingProceduresToLedger vp = Ledger.VotingProcedures $ Map.mapKeys voterToLedger $ Map.map (Map.mapKeys govActionIdToLedger . Map.map votingProcedureToLedger) vp

votingProceduresFromLedger :: Ledger.VotingProcedures Conway.ConwayEra -> GYVotingProcedures
votingProceduresFromLedger (Ledger.VotingProcedures vp) = Map.mapKeys voterFromLedger $ Map.map (Map.mapKeys govActionIdFromLedger . Map.map votingProcedureFromLedger) vp

-- | Combine two voting procedures. Here if a voter has voted on the same proposal in both procedures, the vote from the second procedure is taken.
combineVotingProcedures :: GYVotingProcedures -> GYVotingProcedures -> GYVotingProcedures
combineVotingProcedures = Map.unionWith (flip Map.union)

type GYTxVotingProcedures v = Map GYVoter (GYTxBuildWitness v, Map GYGovActionId GYVotingProcedure)

-- | Combine two voting procedures. Here if a voter has voted on the same proposal in both procedures, the vote from the second procedure is taken. Likewise, witness from the second map is taken in case of conflicts.
combineTxVotingProcedures :: GYTxVotingProcedures v -> GYTxVotingProcedures v -> GYTxVotingProcedures v
combineTxVotingProcedures = Map.unionWith (\(_w1, vp1) (w2, vp2) -> (w2, Map.union vp2 vp1))

data GYProposalProcedurePB = GYProposalProcedurePB
  { propProcPBReturnAddr :: !GYStakeAddress
  , propProcPBGovAction :: !GYGovAction
  , propProcPBAnchor :: !GYAnchor
  }
  deriving stock (Show, Eq, Ord)

data GYProposalProcedure = GYProposalProcedure
  { propProcDeposit :: !Natural
  , propProcReturnAddr :: !GYStakeAddress
  , propProcGovAction :: !GYGovAction
  , propProcAnchor :: !GYAnchor
  }
  deriving stock (Show, Eq, Ord)

completeProposalProcedure :: GYProposalProcedurePB -> Natural -> GYProposalProcedure
completeProposalProcedure GYProposalProcedurePB {..} dep =
  GYProposalProcedure
    { propProcDeposit = dep
    , propProcReturnAddr = propProcPBReturnAddr
    , propProcGovAction = propProcPBGovAction
    , propProcAnchor = propProcPBAnchor
    }

propProcToLedger :: GYProposalProcedure -> Ledger.ProposalProcedure Conway.ConwayEra
propProcToLedger = propProcToLedgerWith id

propProcToDijkstraLedger :: GYProposalProcedure -> Ledger.ProposalProcedure (Api.ShelleyLedgerEra Api.DijkstraEra)
propProcToDijkstraLedger = propProcToLedgerWith $ Ledger.upgradePParamsUpdate $ Ledger.emptyUpgradePParamsUpdate @(Api.ShelleyLedgerEra Api.DijkstraEra)

propProcToLedgerWith :: Ledger.Era era => (Ledger.PParamsUpdate Conway.ConwayEra -> Ledger.PParamsUpdate era) -> GYProposalProcedure -> Ledger.ProposalProcedure era
propProcToLedgerWith fromConway GYProposalProcedure {..} =
  Ledger.ProposalProcedure
    { Ledger.pProcDeposit = fromIntegral propProcDeposit
    , Ledger.pProcReturnAddr = stakeAddressToLedger propProcReturnAddr
    , Ledger.pProcGovAction = govActionToLedgerWith fromConway propProcGovAction
    , Ledger.pProcAnchor = anchorToLedger propProcAnchor
    }

propProcFromLedger :: Ledger.ProposalProcedure Conway.ConwayEra -> GYProposalProcedure
propProcFromLedger = propProcFromLedgerWith id

propProcFromLedgerWith :: (Ledger.PParamsUpdate era -> Ledger.PParamsUpdate Conway.ConwayEra) -> Ledger.ProposalProcedure era -> GYProposalProcedure
propProcFromLedgerWith toConway Ledger.ProposalProcedure {..} =
  GYProposalProcedure
    { propProcDeposit = fromIntegral pProcDeposit
    , propProcReturnAddr = stakeAddressFromLedger pProcReturnAddr
    , propProcGovAction = govActionFromLedgerWith toConway pProcGovAction
    , propProcAnchor = anchorFromLedger pProcAnchor
    }

data GYConstitution = GYConstitution
  { constitutionAnchor :: !GYAnchor
  , constitutionScript :: !(Maybe GYScriptHash)
  }
  deriving stock (Eq, Ord, Show)

constitutionToLedger :: Ledger.Era era => GYConstitution -> Ledger.Constitution era
constitutionToLedger GYConstitution {..} = Ledger.Constitution (anchorToLedger constitutionAnchor) (maybeToStrictMaybe $ scriptHashToLedger <$> constitutionScript)

constitutionFromLedger :: Ledger.Constitution era -> GYConstitution
constitutionFromLedger (Ledger.Constitution a s) = GYConstitution (anchorFromLedger a) (strictMaybeToMaybe $ scriptHashFromLedger <$> s)

data GYGovAction
  = ParameterChange
      -- | Previous governance action id of `ParameterChange` type.
      !(Maybe GYGovActionId)
      -- | Proposed changes to PParams
      !(Ledger.PParamsUpdate Conway.ConwayEra)
      -- | Policy hash protection
      !(Maybe GYScriptHash)
  | HardForkInitiation
      -- | Previous governance action id of `HardForkInitiation` type
      !(Maybe GYGovActionId)
      -- | Proposed new protocol version
      !ProtVer
  | TreasuryWithdrawals
      -- | Proposed treasury withdrawals
      !(Map GYStakeAddress Natural)
      -- | Policy hash protection
      !(Maybe GYScriptHash)
  | NoConfidence
      -- | Previous governance action id of `NoConfidence` or `UpdateCommittee` type
      !(Maybe GYGovActionId)
  | UpdateCommittee
      -- | Previous governance action id of `UpdateCommittee` or `NoConfidence` type
      !(Maybe GYGovActionId)
      -- | Constitutional committee members to be removed
      !(Set (GYCredential 'GYKeyRoleColdCommittee))
      -- | Constitutional committee members to be added
      !(Map (GYCredential 'GYKeyRoleColdCommittee) GYEpochNo)
      -- | New Threshold
      !UnitInterval
  | NewConstitution
      -- | Previous governance action id of `NewConstitution` type
      !(Maybe GYGovActionId)
      !GYConstitution
  | InfoAction
  deriving stock (Eq, Show, Ord)

govActionToLedger :: GYGovAction -> Ledger.GovAction Conway.ConwayEra
govActionToLedger = govActionToLedgerWith id

govActionToLedgerWith :: Ledger.Era era => (Ledger.PParamsUpdate Conway.ConwayEra -> Ledger.PParamsUpdate era) -> GYGovAction -> Ledger.GovAction era
govActionToLedgerWith fromConway ga = case ga of
  ParameterChange mgaid ppup msh -> Ledger.ParameterChange (castPurposeM mgaid) (fromConway ppup) (castScriptHashM msh)
  HardForkInitiation mgaid pv -> Ledger.HardForkInitiation (castPurposeM mgaid) pv
  TreasuryWithdrawals tw msh -> Ledger.TreasuryWithdrawals (Map.mapKeys stakeAddressToLedger $ Map.map fromIntegral tw) (castScriptHashM msh)
  NoConfidence mgaid -> Ledger.NoConfidence (castPurposeM mgaid)
  UpdateCommittee mgaid rm add thr -> Ledger.UpdateCommittee (castPurposeM mgaid) (Set.map credentialToLedger rm) (Map.mapKeys credentialToLedger $ Map.map epochNoToLedger add) thr
  NewConstitution mgaid c -> Ledger.NewConstitution (castPurposeM mgaid) (constitutionToLedger c)
  InfoAction -> Ledger.InfoAction
 where
  ms = maybeToStrictMaybe

  castPurpose :: GYGovActionId -> Ledger.GovPurposeId p
  castPurpose = Ledger.GovPurposeId . govActionIdToLedger

  castPurposeM mgid = ms $ castPurpose <$> mgid

  castScriptHashM sh = ms $ scriptHashToLedger <$> sh

govActionFromLedger :: Ledger.GovAction Conway.ConwayEra -> GYGovAction
govActionFromLedger = govActionFromLedgerWith id

govActionFromLedgerWith :: (Ledger.PParamsUpdate era -> Ledger.PParamsUpdate Conway.ConwayEra) -> Ledger.GovAction era -> GYGovAction
govActionFromLedgerWith toConway ga = case ga of
  Ledger.ParameterChange mgaid ppup msh -> ParameterChange (govActionIdFromLedger' <$> strictMaybeToMaybe mgaid) (toConway ppup) (scriptHashFromLedger <$> strictMaybeToMaybe msh)
  Ledger.HardForkInitiation mgaid pv -> HardForkInitiation (govActionIdFromLedger' <$> strictMaybeToMaybe mgaid) pv
  Ledger.TreasuryWithdrawals tw msh -> TreasuryWithdrawals (Map.mapKeys stakeAddressFromLedger $ Map.map fromIntegral tw) (scriptHashFromLedger <$> strictMaybeToMaybe msh)
  Ledger.NoConfidence mgaid -> NoConfidence (govActionIdFromLedger' <$> strictMaybeToMaybe mgaid)
  Ledger.UpdateCommittee mgaid rm add thr -> UpdateCommittee (govActionIdFromLedger' <$> strictMaybeToMaybe mgaid) (Set.map credentialFromLedger rm) (Map.mapKeys credentialFromLedger $ Map.map epochNoFromLedger add) thr
  Ledger.NewConstitution mgaid c -> NewConstitution (govActionIdFromLedger' <$> strictMaybeToMaybe mgaid) (constitutionFromLedger c)
  Ledger.InfoAction -> InfoAction
 where
  govActionIdFromLedger' (Ledger.GovPurposeId gid) = govActionIdFromLedger gid

data GYGovActionState = GYGovActionState
  { gasId :: !GYGovActionId
  , gasCommitteeVotes :: !(Map (GYCredential 'GYKeyRoleHotCommittee) GYVote)
  , gasDRepVotes :: !(Map (GYCredential 'GYKeyRoleDRep) GYVote)
  , gasStakePoolVotes :: !(Map (GYKeyHash 'GYKeyRoleStakePool) GYVote)
  , gasProposalProcedure :: !GYProposalProcedure
  , gasProposedIn :: !GYEpochNo
  , gasExpiresAfter :: !GYEpochNo
  }
  deriving stock (Eq, Show, Ord)

govActionStateToLedger :: GYGovActionState -> Ledger.GovActionState Conway.ConwayEra
govActionStateToLedger GYGovActionState {..} =
  Ledger.GovActionState
    { Ledger.gasId = govActionIdToLedger gasId
    , Ledger.gasCommitteeVotes = Map.mapKeys credentialToLedger $ Map.map voteToLedger gasCommitteeVotes
    , Ledger.gasDRepVotes = Map.mapKeys credentialToLedger $ Map.map voteToLedger gasDRepVotes
    , Ledger.gasStakePoolVotes = Map.mapKeys keyHashToLedger $ Map.map voteToLedger gasStakePoolVotes
    , Ledger.gasProposalProcedure = propProcToLedger gasProposalProcedure
    , Ledger.gasProposedIn = epochNoToLedger gasProposedIn
    , Ledger.gasExpiresAfter = epochNoToLedger gasExpiresAfter
    }

govActionStateFromLedger :: Ledger.GovActionState Conway.ConwayEra -> GYGovActionState
govActionStateFromLedger = govActionStateFromLedgerWith id

-- | Changes to parameters that the Conway era does not have are left out.
govActionStateFromDijkstraLedger :: Ledger.GovActionState (Api.ShelleyLedgerEra Api.DijkstraEra) -> GYGovActionState
govActionStateFromDijkstraLedger = govActionStateFromLedgerWith $ Ledger.downgradePParamsUpdate ()

govActionStateFromLedgerWith :: (Ledger.PParamsUpdate era -> Ledger.PParamsUpdate Conway.ConwayEra) -> Ledger.GovActionState era -> GYGovActionState
govActionStateFromLedgerWith toConway Ledger.GovActionState {..} =
  GYGovActionState
    { gasId = govActionIdFromLedger gasId
    , gasCommitteeVotes = Map.mapKeys credentialFromLedger $ Map.map voteFromLedger gasCommitteeVotes
    , gasDRepVotes = Map.mapKeys credentialFromLedger $ Map.map voteFromLedger gasDRepVotes
    , gasStakePoolVotes = Map.mapKeys keyHashFromLedger $ Map.map voteFromLedger gasStakePoolVotes
    , gasProposalProcedure = propProcFromLedgerWith toConway gasProposalProcedure
    , gasProposedIn = epochNoFromLedger gasProposedIn
    , gasExpiresAfter = epochNoFromLedger gasExpiresAfter
    }

-- | The full governance state.
data GYGovState = GYGovState
  { cgsProposals :: !GYProposals
  , cgsCommittee :: !(Maybe (Ledger.Committee Conway.ConwayEra))
  , cgsConstitution :: !(Ledger.Constitution Conway.ConwayEra)
  , cgsCurPParams :: !(Ledger.PParams Conway.ConwayEra)
  , cgsPrevPParams :: !(Ledger.PParams Conway.ConwayEra)
  , cgsFuturePParams :: !(Ledger.FuturePParams Conway.ConwayEra)
  , cgsDRepPulsingState :: !(Conway.DRepPulsingState Conway.ConwayEra)
  }
  deriving stock (Eq, Show)

govStateFromLedger :: Conway.ConwayGovState Conway.ConwayEra -> GYGovState
govStateFromLedger Conway.ConwayGovState {..} =
  GYGovState
    { cgsProposals = proposalsFromLedger cgsProposals
    , cgsCommittee = strictMaybeToMaybe cgsCommittee
    , ..
    }

-- | Parameters that the Conway era does not have are left out. The state of the DRep votes is always complete here, because an unfinished one can not be converted.
govStateFromDijkstraLedger :: Conway.ConwayGovState (Api.ShelleyLedgerEra Api.DijkstraEra) -> GYGovState
govStateFromDijkstraLedger Conway.ConwayGovState {..} =
  GYGovState
    { cgsProposals = proposalsFromLedgerWith govActionStateFromDijkstraLedger cgsProposals
    , cgsCommittee = committee <$> strictMaybeToMaybe cgsCommittee
    , cgsConstitution = constitution cgsConstitution
    , cgsCurPParams = pparams cgsCurPParams
    , cgsPrevPParams = pparams cgsPrevPParams
    , cgsFuturePParams = case cgsFuturePParams of
        Ledger.NoPParamsUpdate -> Ledger.NoPParamsUpdate
        Ledger.DefinitePParamsUpdate pp -> Ledger.DefinitePParamsUpdate $ pparams pp
        Ledger.PotentialPParamsUpdate pp -> Ledger.PotentialPParamsUpdate $ pparams <$> pp
    , cgsDRepPulsingState =
        let (Conway.PulsingSnapshot {..}, Conway.RatifyState {..}) = Conway.finishDRepPulser cgsDRepPulsingState
         in Conway.DRComplete
              Conway.PulsingSnapshot {psProposals = govActionState <$> psProposals, ..}
              Conway.RatifyState {rsEnactState = enactState rsEnactState, rsEnacted = govActionState <$> rsEnacted, ..}
    }
 where
  pparams = Ledger.downgradePParams ()
  committee Ledger.Committee {..} = Ledger.Committee {..}
  constitution Ledger.Constitution {..} = Ledger.Constitution {..}
  govActionState = govActionStateToLedger . govActionStateFromDijkstraLedger
  enactState Conway.EnactState {..} =
    Conway.EnactState
      { ensCommittee = committee <$> ensCommittee
      , ensConstitution = constitution ensConstitution
      , ensCurPParams = pparams ensCurPParams
      , ensPrevPParams = pparams ensPrevPParams
      , ..
      }

-- | The active proposals. Those with the same purpose build on one another, which the roots and the graph describe.
data GYProposals = GYProposals
  { pProps :: !(Map GYGovActionId GYGovActionState)
  , pRoots :: !(Conway.GovRelation Conway.PRoot)
  , pGraph :: !(Conway.GovRelation Conway.PGraph)
  }
  deriving stock (Eq, Show)

proposalsFromLedger :: Conway.Proposals Conway.ConwayEra -> GYProposals
proposalsFromLedger = proposalsFromLedgerWith govActionStateFromLedger

proposalsFromLedgerWith :: (Ledger.GovActionState era -> GYGovActionState) -> Conway.Proposals era -> GYProposals
proposalsFromLedgerWith fromLedger proposals =
  GYProposals
    { pProps = Map.mapKeys govActionIdFromLedger $ Map.map fromLedger $ Conway.proposalsActionsMap proposals
    , pRoots = proposals ^. Conway.pRootsL
    , pGraph = proposals ^. Conway.pGraphL
    }
