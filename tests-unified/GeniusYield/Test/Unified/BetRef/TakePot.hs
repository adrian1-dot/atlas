module GeniusYield.Test.Unified.BetRef.TakePot (
  takeBetPotTests,
) where

import Control.Monad.Extra (maybeM)
import Data.Maybe (listToMaybe)
import Test.Tasty (
  TestTree,
  testGroup,
 )

import GeniusYield.HTTP.Errors (someBackendError)
import GeniusYield.Imports
import GeniusYield.OnChain.BetRef.Types
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Test.Unified.BetRef.Operations
import GeniusYield.Test.Unified.BetRef.PlaceBet
import GeniusYield.Test.Utils
import GeniusYield.TxBuilder
import GeniusYield.Types

-- | Our unit tests for taking the bet pot operation
takeBetPotTests :: VersionIsGreaterOrEqual v v => BetRef v -> Setup -> TestTree
takeBetPotTests betRef setup =
  testGroup
    "Take bet pot"
    [ mkPrivnetTestFor_ "Take bet pot" $ takeBetsTest betRef
    , mkPrivnetTestFor_ "Take by wrong guesser" $
        mustBeRefused betRef "Guess is not closest" . wrongGuesserTakeBetsTest betRef
    , mkPrivnetTestFor_ "The first bet matters" $
        mustBeRefused betRef "Guess is not closest" . badUpdatedGuessTakeBetsTest betRef
    , mkPrivnetTestFor_ "Take that can come too early" $ earlyTakeTest betRef
    ]
 where
  mkPrivnetTestFor_ = flip mkPrivnetTestFor setup

takeBetsTest :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
takeBetsTest betRef TestInfo {..} =
  mkTakeBetsTest
    betRef
    betUntilDelta
    betRevealDelta
    (valueFromLovelace 10_000_000)
    [ (w1, OracleAnswerDatum 1, valueFromLovelace 10_000_000)
    , (w2, OracleAnswerDatum 2, valueFromLovelace 20_000_000)
    , (w3, OracleAnswerDatum 3, valueFromLovelace 30_000_000)
    , (w2, OracleAnswerDatum 4, valueFromLovelace 50_000_000)
    ,
      ( w4
      , OracleAnswerDatum 5
      , valueFromLovelace 65_000_000
          <> valueSingleton testGoldAsset 1_000
      )
    ]
    4
    w2
    testWallets

wrongGuesserTakeBetsTest :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
wrongGuesserTakeBetsTest betRef TestInfo {..} =
  mkTakeBetsTest
    betRef
    betUntilDelta
    betRevealDelta
    (valueFromLovelace 10_000_000)
    [ (w1, OracleAnswerDatum 1, valueFromLovelace 10_000_000)
    , (w2, OracleAnswerDatum 2, valueFromLovelace 20_000_000)
    , (w3, OracleAnswerDatum 3, valueFromLovelace 30_000_000)
    , (w2, OracleAnswerDatum 4, valueFromLovelace 50_000_000)
    ,
      ( w4
      , OracleAnswerDatum 5
      , valueFromLovelace 65_000_000
          <> valueSingleton testGoldAsset 1_000
      )
    ]
    5
    w2
    testWallets

badUpdatedGuessTakeBetsTest :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
badUpdatedGuessTakeBetsTest betRef TestInfo {..} =
  mkTakeBetsTest
    betRef
    betUntilDelta
    betRevealDelta
    (valueFromLovelace 10_000_000)
    [ (w1, OracleAnswerDatum 1, valueFromLovelace 10_000_000)
    , (w2, OracleAnswerDatum 2, valueFromLovelace 20_000_000)
    , (w3, OracleAnswerDatum 3, valueFromLovelace 30_000_000)
    , (w2, OracleAnswerDatum 4, valueFromLovelace 50_000_000)
    ,
      ( w4
      , OracleAnswerDatum 5
      , valueFromLovelace 65_000_000
          <> valueSingleton testGoldAsset 1_000
      )
    ]
    2
    w2
    testWallets

-- | A transaction that is only valid once the answer is out can be built, but not one that is valid one slot sooner.
earlyTakeTest :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
earlyTakeTest betRef TestInfo {testWallets = ws@Wallets {w1 = user, w8 = oracle}} = do
  (brp, refScript) <- runDeployScript betRef betUntilDelta 100 (valueFromLovelace 10_000_000) ws
  runMultipleBets betRef brp refScript [(w1, OracleAnswerDatum 1, valueFromLovelace 10_000_000)] ws
  refInput <- asUser user $ addRefInput True (userAddr oracle) (datumFromPlutusData $ OracleAnswerDatum 1)
  betRefAddr <- betRefAddress betRef brp
  GYUTxO {utxoRef} <- head . utxosToList <$> utxosAtAddress betRefAddr Nothing
  skeleton <- takeBets refScript betRef brp utxoRef (userAddr user) refInput
  revealSlot <- slotToInteger <$> enclosingSlotFromTime' (timeFromPlutus $ brpBetReveal brp)
  let validFrom n = asUser user $ buildBetTx betRef skeleton {gytxInvalidBefore = Just . slotFromApi $ fromInteger n}
  void $ validFrom revealSlot
  mustBeRefused betRef "Must be after `RevealTime`" . validFrom $ revealSlot - 1

-- | Trace for taking bet pot.
mkTakeBetsTest ::
  (VersionIsGreaterOrEqual v v, GYTxGameMonad m) =>
  BetRef v ->
  Integer ->
  Integer ->
  GYValue ->
  [Bet] ->
  Integer ->
  -- | Pot taker
  (Wallets -> User) ->
  Wallets ->
  m ()
mkTakeBetsTest betRef betUntil betReveal betStep walletBets answer getTaker ws@Wallets {..} = do
  (brp, refScript) <- runDeployScript betRef betUntil betReveal betStep ws
  runMultipleBets betRef brp refScript walletBets ws
  -- Now lets take the bet
  refInput <- asUser w1 $ addRefInput True (userAddr w8) (datumFromPlutusData $ OracleAnswerDatum answer)
  let taker = getTaker ws
  betRefAddr <- betRefAddress betRef brp
  GYUTxO {utxoRef, utxoValue} <-
    head . utxosToList
      <$> utxosAtAddress betRefAddr Nothing
  currSlot <- slotToInteger <$> slotOfCurrentBlock
  let waitUntil = slotFromApi (fromInteger $ currSlot + betReveal)
  gyLogDebug' "" $ "waiting till slot: " <> show waitUntil
  waitUntilSlot_ waitUntil
  withWalletBalancesCheckSimple [taker := utxoValue]
    . asUser taker
    . void
    $ takeBetsRun refScript betRef brp utxoRef refInput

-- | Run to call the `takeBets` operation.
takeBetsRun :: (VersionIsGreaterOrEqual v v, GYTxMonad m) => GYTxOutRef -> BetRef v -> BetRefParams -> GYTxOutRef -> GYTxOutRef -> m GYTxId
takeBetsRun refScript betRef brp toConsume refInput = do
  addr <-
    maybeM
      (throwAppError $ someBackendError "No own addresses")
      pure
      $ listToMaybe <$> ownAddresses
  skeleton <- takeBets refScript betRef brp toConsume addr refInput
  submitBetTx betRef skeleton
