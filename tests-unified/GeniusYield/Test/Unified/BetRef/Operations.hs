{-# LANGUAGE TemplateHaskell #-}

module GeniusYield.Test.Unified.BetRef.Operations (
  mkScript,
  BetRef (..),
  betRefV2,
  betRefV3,
  betRefV4,
  buildBetTx,
  submitBetTx,
  mustBeRefused,
  betRefAddress,
  placeBet,
  takeBets,
) where

import Data.ByteString (ByteString)
import Data.Default (def)
import Data.FileEmbed
import Data.List (isInfixOf)
import GeniusYield.Imports
import GeniusYield.OnChain.BetRef.Types
import GeniusYield.Test.Utils (mustFailWith)
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
import GeniusYield.TxBuilder
import GeniusYield.Types

{- | Queries the cuurent slot, calculates parameters and builds
a script that is ready to be deployed.
-}
mkScript ::
  GYTxQueryMonad m =>
  BetRef v ->
  -- | How many slots betting should be open
  Integer ->
  -- | How many slots should pass before oracle reveals answer
  Integer ->
  -- | Oracle PKH
  GYPubKeyHash ->
  -- | Bet step value
  GYValue ->
  m (BetRefParams, GYScript v)
mkScript betRef betUntil betReveal oraclePkh betStep = do
  currSlot <- slotToInteger <$> slotOfCurrentBlock
  -- Calculate params for the script
  let betUntil' = slotFromApi $ fromInteger $ currSlot + betUntil
  let betReveal' = slotFromApi $ fromInteger $ currSlot + betReveal
  betUntilTime <- slotToBeginTime betUntil'
  betRevealTime <- slotToBeginTime betReveal'
  let params =
        BetRefParams
          (pubKeyHashToPlutus oraclePkh)
          -- The last millisecond before the slot, so that a transaction can last until the slot starts, and not longer.
          (timeToPlutus betUntilTime - 1)
          (timeToPlutus betRevealTime)
          (valueToPlutus betStep)
  gyLogDebug' "" $ printf "Parameters: %s" (show params)
  pure (params, brValidator betRef params)

-- | The bet in one version of Plutus, and the format that its transactions have.
data BetRef v = BetRef
  { brValidator :: !(BetRefParams -> GYScript v)
  , brFormat :: !GYEra
  , brSaysWhy :: !Bool
  -- ^ Whether the script says why it refuses a transaction. The compiled one for Plutus V2 does not.
  }

betRefV2 :: BetRef PlutusV2
betRefV2 = BetRef (validatorFrom $(makeRelativeToProject "./data/compiled-scripts/bet-ref-validator.bp" >>= embedFile)) GYConway False

betRefV3 :: GYEra -> BetRef PlutusV3
betRefV3 era = BetRef (validatorFrom $(makeRelativeToProject "./data/compiled-scripts/bet-ref-validator-v3.bp" >>= embedFile)) era True

betRefV4 :: BetRef PlutusV4
betRefV4 = BetRef (validatorFrom $(makeRelativeToProject "./data/compiled-scripts/bet-ref-validator-v4.bp" >>= embedFile)) GYDijkstra True

-- | Must fail because a script refuses the transaction for this reason, and not because it can not run at all.
mustBeRefused :: GYTxGameMonad m => BetRef v -> String -> m a -> m ()
mustBeRefused BetRef {brSaysWhy} reason = mustFailWith $ \case
  GYBuildTxException e@GYBuildTxBodyErrorAutoBalance {} -> all (`isInfixOf` show e) $ "terminated because of an error" : [reason | brSaysWhy]
  _anyOther -> False

-- | Validator in question, obtained after giving required parameters.
validatorFrom :: SingPlutusVersionI v => ByteString -> BetRefParams -> GYScript v
validatorFrom blueprint brp = case extractBlueprintValidator blueprint of
  Left e -> error $ "unable to read bet-ref validator, " <> e
  Right s -> applyParam s brp

-- | Builds a transaction in the format of the bet.
buildBetTx :: GYTxBuilderMonad m => BetRef v -> GYTxSkeleton v -> m GYTxBody
buildBetTx BetRef {brFormat} = buildTxBodyWithExtraConfiguration def {gytxecEra = brFormat}

-- | Builds a transaction in the format of the bet, and submits it.
submitBetTx :: GYTxMonad m => BetRef v -> GYTxSkeleton v -> m GYTxId
submitBetTx betRef skeleton = buildBetTx betRef skeleton >>= signAndSubmitConfirmed

-- | Address of the validator, given params.
betRefAddress :: (HasCallStack, GYTxQueryMonad m) => BetRef v -> BetRefParams -> m GYAddress
betRefAddress betRef brp = scriptAddress $ brValidator betRef brp

-- | Operation to place bet.
placeBet ::
  (HasCallStack, GYTxQueryMonad m, VersionIsGreaterOrEqual v v) =>
  -- | Reference Script.
  GYTxOutRef ->
  BetRef v ->
  -- | Validator Params.
  BetRefParams ->
  -- | Guess.
  OracleAnswerDatum ->
  -- | Bet amount to place.
  GYValue ->
  -- | Own address.
  GYAddress ->
  -- | Reference to previous bets UTxO (if any).
  Maybe GYTxOutRef ->
  m (GYTxSkeleton v)
placeBet refScript betRef brp guess bet ownAddr mPreviousBetsUtxoRef = do
  gyLogDebug' "" $ printf "ownAddr: %s" (show ownAddr)
  gyLogDebug' "" $ printf "refOut: %s" (show mPreviousBetsUtxoRef)

  pkh <- addressToPubKeyHash' ownAddr
  betAddr <- betRefAddress betRef brp
  case mPreviousBetsUtxoRef of
    -- This is the first bet.
    Nothing -> do
      return $
        mustHaveOutput $
          GYTxOut
            { gyTxOutAddress = betAddr
            , gyTxOutValue = bet
            , gyTxOutDatum = Just (datumFromPlutusData $ BetRefDatum [(pubKeyHashToPlutus pkh, guess)] (valueToPlutus bet), GYTxOutDontUseInlineDatum)
            , gyTxOutRefS = Nothing
            }
    -- Need to append to previous.
    Just previousBetsUtxoRef -> do
      previousUtxo <- utxoAtTxOutRef' previousBetsUtxoRef
      gyLogDebug' "" $ printf "1. previousUtxo: %s" (show previousUtxo)
      (_addr, previousValue, dat@(BetRefDatum previousGuesses _previousBet)) <- utxoDatum' previousUtxo
      gyLogDebug' "" $ printf "2. previous guesses %s" (show previousGuesses)
      betUntilSlot <- enclosingSlotFromTime' (timeFromPlutus $ brpBetUntil brp)
      gyLogDebug' "" $ printf "3. bet until slot %s" (show betUntilSlot)
      -- The network can only convert slots to times for a while ahead, 300 slots in the private network. So the
      -- transaction ends sooner than the betting, if that is further away.
      currSlot <- slotOfCurrentBlock
      let invalidAfter = min betUntilSlot $ unsafeAdvanceSlot currSlot 200
      return $
        input betRef brp refScript previousBetsUtxoRef dat (Bet guess)
          <> mustHaveOutput
            GYTxOut
              { gyTxOutAddress = betAddr
              , gyTxOutValue = bet <> previousValue
              , gyTxOutDatum =
                  Just
                    ( datumFromPlutusData $ BetRefDatum ((pubKeyHashToPlutus pkh, guess) : previousGuesses) (valueToPlutus bet)
                    , GYTxOutDontUseInlineDatum
                    )
              , gyTxOutRefS = Nothing
              }
          <> isInvalidAfter invalidAfter
          <> mustBeSignedBy pkh

-- | Operation to take UTxO corresponding to previous bets.
takeBets ::
  (HasCallStack, GYTxQueryMonad m, VersionIsGreaterOrEqual v v) =>
  -- | Reference Script.
  GYTxOutRef ->
  BetRef v ->
  -- | Validator params.
  BetRefParams ->
  -- | Script UTxO to consume.
  GYTxOutRef ->
  -- | Own address.
  GYAddress ->
  -- | Oracle reference input.
  GYTxOutRef ->
  m (GYTxSkeleton v)
takeBets refScript betRef brp previousBetsUtxoRef ownAddr oracleRefInput = do
  pkh <- addressToPubKeyHash' ownAddr
  previousUtxo <- utxoAtTxOutRef' previousBetsUtxoRef
  (_addr, _previousValue, dat) <- utxoDatum' previousUtxo
  betRevealSlot <- enclosingSlotFromTime' (timeFromPlutus $ brpBetReveal brp)
  return $
    input betRef brp refScript previousBetsUtxoRef dat Take
      <> isInvalidBefore betRevealSlot
      <> mustHaveRefInput oracleRefInput
      <> mustBeSignedBy pkh

-- | Utility function to consume script UTxO.
input :: VersionIsGreaterOrEqual v v => BetRef v -> BetRefParams -> GYTxOutRef -> GYTxOutRef -> BetRefDatum -> BetRefAction -> GYTxSkeleton v
input betRef brp refScript inputRef dat red =
  mustHaveInput
    GYTxIn
      { gyTxInTxOutRef = inputRef
      , gyTxInWitness =
          GYTxInWitnessScript
            (GYBuildPlutusScriptReference refScript $ brValidator betRef brp)
            (Just $ datumFromPlutusData dat)
            (redeemerFromPlutusData red)
      }
