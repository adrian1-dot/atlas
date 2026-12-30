{-# LANGUAGE NoImplicitPrelude #-}

-- | "GeniusYield.OnChain.TestToken" for Plutus V4. The redeemer must be the amount.
module GeniusYield.OnChain.TestTokenV4 (
  mkTestTokenPolicy,
) where

import PlutusLedgerApi.V4
import PlutusTx.List (any)
import PlutusTx.Prelude

{-# INLINEABLE mkTestTokenPolicy #-}

-- | The first arguments are the amount, the 'TokenName' and the 'TxOutRef', as data.
mkTestTokenPolicy :: BuiltinData -> BuiltinData -> BuiltinData -> BuiltinData -> BuiltinUnit
mkTestTokenPolicy amt' tn' utxo' ctx' =
  check
    $ traceIfFalse "UTxO not consumed" (any (\i -> txInInfoOutRef i == utxo) $ txInfoInputs info)
    && traceIfFalse "wrong redeemer" (unsafeFromBuiltinData (getRedeemer $ scriptContextRedeemer ctx) == amt)
    && case scriptContextScriptInfo ctx of
      MintingScript cs -> traceIfFalse "wrong token or amount" (flattenValue (mintValueMinted $ txInfoMint info) == [(cs, tn, amt)])
      _anyOther -> traceError "Not minting"
 where
  amt = unsafeFromBuiltinData amt' :: Integer
  tn = unsafeFromBuiltinData tn' :: TokenName
  utxo = unsafeFromBuiltinData utxo' :: TxOutRef
  ctx = unsafeFromBuiltinData ctx' :: ScriptContext
  info = scriptContextTxInfo ctx
