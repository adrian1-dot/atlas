{-# LANGUAGE NoImplicitPrelude #-}

-- | Plutus V4 scripts that read what is new in that version.
module GeniusYield.OnChain.GuardsV4 (
  mkPurposeScript,
  mkPaymentGuard,
) where

import PlutusLedgerApi.V4
import PlutusTx.AssocMap qualified as Map
import PlutusTx.List (all, any, filter, foldr, map)
import PlutusTx.Prelude

{-# INLINEABLE mkPurposeScript #-}

{- | Can be used for everything, but only accepts the redeemer that says for what: the number of the constructor in 'ScriptInfo'. To spend
an output, that is 10 plus the number in its datum.
-}
mkPurposeScript :: BuiltinData -> BuiltinUnit
mkPurposeScript ctx' = check $ traceIfFalse "wrong redeemer" $ unsafeFromBuiltinData (getRedeemer $ scriptContextRedeemer ctx) == expected
 where
  ctx = unsafeFromBuiltinData ctx' :: ScriptContext
  expected :: Integer
  expected = case scriptContextScriptInfo ctx of
    MintingScript _ -> 0
    SpendingScript _ (Just (Datum d)) -> 10 + unsafeFromBuiltinData d
    SpendingScript _ Nothing -> traceError "no datum"
    WithdrawingScript _ -> 2
    CertifyingScript _ _ -> 3
    VotingScript _ -> 4
    ProposingScript _ _ -> 5
    GuardingScript _ _ -> 6

{-# INLINEABLE mkPaymentGuard #-}

{- | A guard for the outermost transaction. Whoever signs an inner transaction asks for it with a datum: a public key hash, and the lovelace
that it must get. Only the outputs of the outermost transaction count, because the change of an inner one goes to its owner as well.
-}
mkPaymentGuard :: BuiltinData -> BuiltinUnit
mkPaymentGuard ctx' = check $ case scriptContextScriptInfo ctx of
  GuardingScript _ (Just top) ->
    let
      asked = Map.toList $ topTxInfoDatums top
      payments = map (\(_, Datum d) -> unsafeFromBuiltinData d) asked :: [(PubKeyHash, Integer)]
      isInner txId = any (\inner -> txInfoId inner == txId) $ topTxInfoSubTransactions top
      total :: PubKeyHash -> [(PubKeyHash, Integer)] -> Integer
      total key = foldr (+) 0 . map snd . filter (\(key', _) -> key' == key)
     in
      traceIfFalse "asked by another transaction" (all (isInner . fst) asked)
        && traceIfFalse "not paid enough" (all (\(key, _) -> total key paid >= total key payments) payments)
  _anyOther -> traceError "not the guard of the outermost transaction"
 where
  ctx = unsafeFromBuiltinData ctx' :: ScriptContext
  paid = map (\o -> (keyOf o, valueOf (txOutValue o) adaSymbol adaToken)) $ txInfoOutputs $ scriptContextTxInfo ctx
  -- No key has an empty hash.
  keyOf o = case toPubKeyHash $ txOutAddress o of
    Just key -> key
    Nothing -> PubKeyHash emptyByteString
