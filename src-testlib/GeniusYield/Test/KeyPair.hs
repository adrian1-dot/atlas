{- |
Module      : GeniusYield.Test.KeyPair
Description : Conversions to and from the key pairs of the ledger's test library
Copyright   : (c) 2025 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Test.KeyPair (
  signingKeyToLedgerKeyPair,
  signingKeyFromLedgerKeyPair,
) where

import GeniusYield.Types
import Test.Cardano.Ledger.Core.KeyPair (KeyPair (..))

signingKeyToLedgerKeyPair :: GYSigningKey kr -> KeyPair (GYKeyRoleToLedger kr)
signingKeyToLedgerKeyPair skey =
  KeyPair
    { vKey = verificationKeyToLedger $ getVerificationKey skey
    , sKey = signingKeyToLedger skey
    }

signingKeyFromLedgerKeyPair :: KeyPair (GYKeyRoleToLedger kr) -> GYSigningKey kr
signingKeyFromLedgerKeyPair = signingKeyFromLedger . sKey
