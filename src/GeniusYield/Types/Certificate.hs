{- |
Module      : GeniusYield.Types.Certificate
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Types.Certificate (
  GYCertificatePreBuild (..),
  GYCertificate (..),
  finaliseCert,
  certificateToApi,
  certificateFromApiMaybe,
  certificateToStakeCredential,
) where

import Cardano.Api.Experimental qualified as Exp (IsEra (..), obtainCommonConstraints)
import Cardano.Api.Experimental.Certificate qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger
import Cardano.Ledger.Coin qualified as Ledger
import Cardano.Ledger.Conway.Core qualified as Ledger
import Cardano.Ledger.Keys qualified as Ledger
import Control.Lens ((^.))
import GHC.Natural (Natural)
import GeniusYield.Imports ((&))
import GeniusYield.Types.Anchor
import GeniusYield.Types.Credential (
  GYCredential (GYCredentialByKey),
  GYStakeCredential,
  credentialFromLedger,
  credentialToLedger,
  stakeCredentialFromLedger,
  stakeCredentialToLedger,
 )
import GeniusYield.Types.Delegatee (
  GYDelegatee,
  delegateeFromLedger,
  delegateeToLedger,
 )
import GeniusYield.Types.Epoch (GYEpochNo, epochNoFromLedger, epochNoToLedger)
import GeniusYield.Types.KeyHash
import GeniusYield.Types.KeyRole
import GeniusYield.Types.Pool (GYPoolParams (..), poolParamsFromLedger, poolParamsToLedger)
import GeniusYield.Types.ProtocolParameters (ApiProtocolParameters, conwayProtocolParameters)

-- | Certificate state before building the transaction.
data GYCertificatePreBuild
  = GYStakeAddressRegistrationCertificatePB !GYStakeCredential
  | GYStakeAddressDeregistrationCertificatePB !GYStakeCredential
  | GYStakeAddressDelegationCertificatePB !GYStakeCredential !GYDelegatee
  | GYStakeAddressRegistrationDelegationCertificatePB !GYStakeCredential !GYDelegatee
  | GYDRepRegistrationCertificatePB !(GYCredential 'GYKeyRoleDRep) !(Maybe GYAnchor)
  | GYDRepUpdateCertificatePB !(GYCredential 'GYKeyRoleDRep) !(Maybe GYAnchor)
  | GYDRepUnregistrationCertificatePB !(GYCredential 'GYKeyRoleDRep) !Natural
  | GYStakePoolRegistrationCertificatePB !GYPoolParams
  | GYStakePoolRetirementCertificatePB !(GYKeyHash 'GYKeyRoleStakePool) !GYEpochNo
  | GYCommitteeHotKeyAuthCertificatePB !(GYCredential 'GYKeyRoleColdCommittee) !(GYCredential 'GYKeyRoleHotCommittee)
  | GYCommitteeColdKeyResignationCertificatePB !(GYCredential 'GYKeyRoleColdCommittee) !(Maybe GYAnchor)
  deriving stock (Eq, Ord, Show)

-- | Certificate state after populating missing entries from `GYCertificatePreBuild`.
data GYCertificate
  = GYStakeAddressRegistrationCertificate !Natural !GYStakeCredential
  | GYStakeAddressDeregistrationCertificate !Natural !GYStakeCredential
  | GYStakeAddressDelegationCertificate !GYStakeCredential !GYDelegatee
  | GYStakeAddressRegistrationDelegationCertificate !Natural !GYStakeCredential !GYDelegatee
  | GYDRepRegistrationCertificate !Natural !(GYCredential 'GYKeyRoleDRep) !(Maybe GYAnchor)
  | GYDRepUpdateCertificate !(GYCredential 'GYKeyRoleDRep) !(Maybe GYAnchor)
  | GYDRepUnregistrationCertificate !(GYCredential 'GYKeyRoleDRep) !Natural
  | GYStakePoolRegistrationCertificate !GYPoolParams
  | GYStakePoolRetirementCertificate !(GYKeyHash 'GYKeyRoleStakePool) !GYEpochNo
  | GYCommitteeHotKeyAuthCertificate !(GYCredential 'GYKeyRoleColdCommittee) !(GYCredential 'GYKeyRoleHotCommittee)
  | GYCommitteeColdKeyResignationCertificate !(GYCredential 'GYKeyRoleColdCommittee) !(Maybe GYAnchor)
  deriving stock (Eq, Ord, Show)

-- FIXME: Stake address unregistration should make use of deposit that was actually used when registering earlier.
finaliseCert :: ApiProtocolParameters -> GYCertificatePreBuild -> GYCertificate
finaliseCert (conwayProtocolParameters -> pp) = \case
  GYStakeAddressRegistrationCertificatePB sc -> GYStakeAddressRegistrationCertificate ppDep' sc
  GYStakeAddressDeregistrationCertificatePB sc -> GYStakeAddressDeregistrationCertificate ppDep' sc
  GYStakeAddressDelegationCertificatePB sc del -> GYStakeAddressDelegationCertificate sc del
  GYStakeAddressRegistrationDelegationCertificatePB sc del -> GYStakeAddressRegistrationDelegationCertificate ppDep' sc del
  GYDRepRegistrationCertificatePB cred manchor -> GYDRepRegistrationCertificate ppDRepDeposit' cred manchor
  GYDRepUpdateCertificatePB cred manchor -> GYDRepUpdateCertificate cred manchor
  GYDRepUnregistrationCertificatePB cred dep -> GYDRepUnregistrationCertificate cred dep
  GYStakePoolRegistrationCertificatePB poolParams -> GYStakePoolRegistrationCertificate poolParams
  GYStakePoolRetirementCertificatePB poolId epoch -> GYStakePoolRetirementCertificate poolId epoch
  GYCommitteeHotKeyAuthCertificatePB cold hot -> GYCommitteeHotKeyAuthCertificate cold hot
  GYCommitteeColdKeyResignationCertificatePB cold manchor -> GYCommitteeColdKeyResignationCertificate cold manchor
 where
  Ledger.Coin ppDep = pp ^. Ledger.ppKeyDepositL
  ppDep' :: Natural = fromIntegral ppDep
  Ledger.Coin ppDRepDeposit = pp ^. Ledger.ppDRepDepositL
  ppDRepDeposit' :: Natural = fromIntegral ppDRepDeposit

certificateToApi :: forall era. Exp.IsEra era => GYCertificate -> Exp.Certificate (LedgerEra era)
certificateToApi cert = Exp.obtainCommonConstraints (Exp.useEra @era) $ Exp.Certificate $ case cert of
  GYStakeAddressRegistrationCertificate dep sc -> Ledger.RegDepositTxCert (f sc) (fromIntegral dep)
  GYStakeAddressDeregistrationCertificate ref sc -> Ledger.UnRegDepositTxCert (f sc) (fromIntegral ref)
  GYStakeAddressDelegationCertificate sc del -> Ledger.DelegTxCert (f sc) (g del)
  GYStakeAddressRegistrationDelegationCertificate dep sc del -> Ledger.RegDepositDelegTxCert (f sc) (g del) (fromIntegral dep)
  GYDRepRegistrationCertificate dep cred manchor -> Ledger.RegDRepTxCert (credentialToLedger cred) (fromIntegral dep) (h manchor)
  GYDRepUpdateCertificate cred manchor -> Ledger.UpdateDRepTxCert (credentialToLedger cred) (h manchor)
  GYDRepUnregistrationCertificate cred refund -> Ledger.UnRegDRepTxCert (credentialToLedger cred) (fromIntegral refund)
  GYStakePoolRegistrationCertificate poolParams -> Ledger.RegPoolTxCert (poolParamsToLedger poolParams)
  GYStakePoolRetirementCertificate poolId epoch -> Ledger.RetirePoolTxCert (keyHashToLedger poolId) (epochNoToLedger epoch)
  GYCommitteeHotKeyAuthCertificate cold hot -> Ledger.AuthCommitteeHotKeyTxCert (credentialToLedger cold) (credentialToLedger hot)
  GYCommitteeColdKeyResignationCertificate cold manchor -> Ledger.ResignCommitteeColdTxCert (credentialToLedger cold) (h manchor)
 where
  f = stakeCredentialToLedger
  g = delegateeToLedger
  h manchor = Ledger.maybeToStrictMaybe (anchorToLedger <$> manchor)

certificateFromApiMaybe :: forall era. Exp.IsEra era => Exp.Certificate (LedgerEra era) -> Maybe GYCertificate
certificateFromApiMaybe (Exp.Certificate x) = Exp.obtainCommonConstraints (Exp.useEra @era) $ case x of
  Ledger.RegDepositTxCert sc dep -> Just $ GYStakeAddressRegistrationCertificate (fromIntegral dep) (f sc)
  Ledger.UnRegDepositTxCert sc ref -> Just $ GYStakeAddressDeregistrationCertificate (fromIntegral ref) (f sc)
  Ledger.DelegTxCert sc del -> Just $ GYStakeAddressDelegationCertificate (f sc) (g del)
  Ledger.RegDepositDelegTxCert sc del dep -> Just $ GYStakeAddressRegistrationDelegationCertificate (fromIntegral dep) (f sc) (g del)
  Ledger.RegDRepTxCert cred dep manchor -> Just $ GYDRepRegistrationCertificate (fromIntegral dep) (credentialFromLedger cred) (h manchor)
  Ledger.UpdateDRepTxCert cred manchor -> Just $ GYDRepUpdateCertificate (credentialFromLedger cred) (h manchor)
  Ledger.UnRegDRepTxCert cred refund -> Just $ GYDRepUnregistrationCertificate (credentialFromLedger cred) (fromIntegral refund)
  Ledger.AuthCommitteeHotKeyTxCert cold hot -> Just $ GYCommitteeHotKeyAuthCertificate (credentialFromLedger cold) (credentialFromLedger hot)
  Ledger.ResignCommitteeColdTxCert cold manchor -> Just $ GYCommitteeColdKeyResignationCertificate (credentialFromLedger cold) (h manchor)
  Ledger.RegPoolTxCert poolParams -> Just $ GYStakePoolRegistrationCertificate (poolParamsFromLedger poolParams)
  Ledger.RetirePoolTxCert poolId epoch -> Just $ GYStakePoolRetirementCertificate (keyHashFromLedger poolId) (epochNoFromLedger epoch)
  -- The certificates of the Shelley era, which name no deposit.
  _otherwise -> Nothing
 where
  f = stakeCredentialFromLedger
  g = delegateeFromLedger
  h manchor = Ledger.strictMaybeToMaybe (anchorFromLedger <$> manchor)

-- | This casts relevant credentials to stake credentials as that's how cardano-api treats these under the hood, which is nonetheless ugly.
certificateToStakeCredential :: GYCertificate -> GYStakeCredential
certificateToStakeCredential = \case
  GYStakeAddressRegistrationCertificate _ sc -> sc
  GYStakeAddressDeregistrationCertificate _ sc -> sc
  GYStakeAddressDelegationCertificate sc _ -> sc
  GYStakeAddressRegistrationDelegationCertificate _ sc _ -> sc
  GYDRepRegistrationCertificate _ cred _ -> castCred cred
  GYDRepUpdateCertificate cred _ -> castCred cred
  GYDRepUnregistrationCertificate cred _ -> castCred cred
  GYStakePoolRegistrationCertificate GYPoolParams {poolId} -> castCred $ GYCredentialByKey poolId
  GYStakePoolRetirementCertificate poolId _ -> castCred $ GYCredentialByKey poolId
  GYCommitteeHotKeyAuthCertificate cold _ -> castCred cold
  GYCommitteeColdKeyResignationCertificate cold _ -> castCred cold
 where
  castCred cred = credentialToLedger cred & Ledger.coerceKeyRole & credentialFromLedger
