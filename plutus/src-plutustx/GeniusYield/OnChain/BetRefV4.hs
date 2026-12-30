{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

-- | "GeniusYield.OnChain.BetRef" for Plutus V4, with the same rules.
module GeniusYield.OnChain.BetRefV4 (
  mkBetRefValidator,
) where

import GeniusYield.OnChain.BetRef.Types
import PlutusLedgerApi.V4
import PlutusLedgerApi.V4.Contexts (
  findDatum,
  findOwnInput,
  getContinuingOutputs,
 )
import PlutusTx.List (all, filter, find, null)
import PlutusTx.Prelude as PlutusTx

{-# INLINEABLE mkBetRefValidator #-}

-- | Untyped wrapper around `mkBetRefValidator'`. The first argument is meant to be data encoded 'BetRefParams'.
mkBetRefValidator :: BuiltinData -> BuiltinData -> BuiltinUnit
mkBetRefValidator params ctx' = check $ mkBetRefValidator' (unsafeFromBuiltinData params) dat (unsafeFromBuiltinData $ getRedeemer $ scriptContextRedeemer ctx) ctx
 where
  ctx = unsafeFromBuiltinData ctx'
  dat = case scriptContextScriptInfo ctx of
    SpendingScript _ (Just d) -> unsafeFromBuiltinData $ getDatum d
    _anyOther -> traceError "Not spending an output with a datum"

{-# INLINEABLE mkBetRefValidator' #-}
mkBetRefValidator' :: BetRefParams -> BetRefDatum -> BetRefAction -> ScriptContext -> Bool
mkBetRefValidator' (BetRefParams oraclePkh betUntil betReveal betStep) (BetRefDatum previousGuesses previousBet) brAction ctx =
  case brAction of
    Bet guess ->
      let
        sOut = case getContinuingOutputs ctx of
          [sOut'] -> sOut'
          _anyOtherMatch -> traceError "Expected only one continuing output."
        outValue = txOutValue sOut
        inValue = case findOwnInput ctx of
          Nothing -> traceError "Own input is missing"
          Just x -> txOutValue (txInInfoResolved x)
        (guessesOut, betOut) = case outputToDatum sOut of
          Nothing -> traceError "Could not resolve for script output datum"
          Just (BetRefDatum guessesOut' betOut') -> (guessesOut', betOut')
       in
        traceIfFalse
          "Must be before `BetUntil` time"
          (case untilExclusive validRange of Just end -> end - POSIXTime 1 <= betUntil; Nothing -> False)
          && traceIfFalse
            "Guesses update is wrong"
            ((signerPkh, guess) : previousGuesses == guessesOut)
          && traceIfFalse
            "The current bet must be more than the previous bet by atleast `brpBetStep` amount"
            (outValue `geq` (inValue <> previousBet <> betStep))
          && traceIfFalse
            "Out bet is wrong"
            (inValue == outValue - betOut)
    Take ->
      let
        -- Note that `find` returns the first match. Since we were always prepending, this is valid.
        Just guess = find ((== signerPkh) . fst) previousGuesses
        oracleIn = case filter (isNothing . txOutReferenceScript) (txInInfoResolved <$> txInfoReferenceInputs info) of
          [oracleIn'] -> oracleIn'
          [] -> traceError "No reference input provided"
          _anyOtherMatch -> traceError "Expected only one reference input"
        oracleAnswer = case outputToDatum oracleIn of
          Nothing -> traceError "Could not resolve for datum"
          Just (OracleAnswerDatum oracleAnswer') -> oracleAnswer'
        guessDiff = getGuessDiff $ snd guess
        getGuessDiff (OracleAnswerDatum g) = abs (oracleAnswer - g)
       in
        traceIfFalse
          "Must be after `RevealTime`"
          (case fromInclusive validRange of Just start -> start >= betReveal; Nothing -> False)
          && traceIfFalse
            "Must fully spend Script"
            (null (getContinuingOutputs ctx))
          && traceIfFalse
            "Reference input must be from Oracle address (wrt Payment part)"
            (toPubKeyHash (txOutAddress oracleIn) == Just oraclePkh)
          && traceIfFalse
            "Guess is not closest"
            (all (\pg -> getGuessDiff (snd pg) >= guessDiff) previousGuesses)
 where
  info :: TxInfo
  info = scriptContextTxInfo ctx

  validRange :: POSIXTimeRange
  validRange = txInfoValidRange info

  -- The keys that must sign are guards. Scripts can be guards as well, but they are not signatories.
  signerPkh :: PubKeyHash
  signerPkh = case filter isKey $ txInfoGuards info of
    [PubKeyCredential signerPkh'] -> signerPkh'
    [] -> traceError "No signatory"
    _anyOtherMatch -> traceError "Expected only one signatory"
  isKey = \case
    PubKeyCredential _ -> True
    ScriptCredential _ -> False

  outputToDatum :: FromData b => TxOut -> Maybe b
  outputToDatum o = case txOutDatum o of
    NoOutputDatum -> Nothing
    OutputDatum d -> processDatum d
    OutputDatumHash dh -> processDatum =<< findDatum dh info
   where
    processDatum = fromBuiltinData . getDatum
