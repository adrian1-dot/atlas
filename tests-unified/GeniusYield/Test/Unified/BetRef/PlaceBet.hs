module GeniusYield.Test.Unified.BetRef.PlaceBet (
  placeBetTests,
  runDeployScript,
  runMultipleBets,
  Bet,
  betUntilDelta,
  betRevealDelta,
) where

import Control.Monad.Extra (maybeM)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Test.Tasty (
  TestTree,
  testGroup,
 )

import GeniusYield.HTTP.Errors
import GeniusYield.Imports
import GeniusYield.OnChain.BetRef.Types
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Test.Unified.BetRef.Operations
import GeniusYield.Test.Utils
import GeniusYield.TxBuilder
import GeniusYield.Types

{- | Test environment 'WalletInfo' among other things provides nine wallets that
be used in tests. For convenience we assign some meaningful names to them.
-}
admin, oracle, holder :: Wallets -> User
admin = w1 -- Runs some administrative action, e.g. deplys the script
oracle = w8 -- A user that is going to reveal the answer
holder = w9 -- A user to store the reference script

-- | In slots of 0.1 seconds. Several bets have to be confirmed one after the other in this time, on slow machines too.
betUntilDelta :: Integer
betUntilDelta = 600

betRevealDelta :: Integer
betRevealDelta = 300

-- | Test suite for a private testnet
placeBetTests :: VersionIsGreaterOrEqual v v => BetRef v -> Setup -> TestTree
placeBetTests betRef setup =
  testGroup
    "Place bet"
    [ mkPrivnetTestFor_ "Simple tx" simpleTxTest
    , mkPrivnetTestFor_ "Placing first bet" $ firstBetTest' betRef
    , mkPrivnetTestFor_ "Multiple bets" $ multipleBetsTest betRef
    , mkPrivnetTestFor' "Multiple bets - too small step" GYDebug setup $
        mustBeRefused betRef "The current bet must be more than the previous bet"
          . failingMultipleBetsTest betRef
    , mkPrivnetTestFor_ "A bet that can come too late" $ lateBetTest betRef
    ]
 where
  mkPrivnetTestFor_ = flip mkPrivnetTestFor setup

-- -----------------------------------------------------------------------------
-- Simple tx
-- -----------------------------------------------------------------------------

{- | Trace for a super-simple spending transaction. This function combines
the  runner and the test for simplicity's sake.
-}
simpleTxTest :: GYTxGameMonad m => TestInfo -> m ()
simpleTxTest (testWallets -> Wallets {w1}) = do
  withWalletBalancesCheckSimple [w1 := valueFromLovelace (-100_000_000)]
    . asUser w1
    $ do
      skeleton <- mkTrivialTx
      gyLogDebug' "" $ printf "tx skeleton: %s" (show skeleton)
      txId <- buildTxBody skeleton >>= signAndSubmitConfirmed
      gyLogDebug' "" $ printf "tx submitted, txId: %s" txId

-- Pretend off-chain code written in 'GYTxUserQueryMonad m'
mkTrivialTx :: GYTxUserQueryMonad m => m (GYTxSkeleton 'PlutusV2)
mkTrivialTx = do
  addr <-
    maybeM
      (throwAppError $ someBackendError "No own addresses")
      pure
      $ listToMaybe <$> ownAddresses
  gyLogDebug' "" $ printf "ownAddr: %s" (show addr)
  pkh <- addressToPubKeyHash' addr
  let targetAddr = unsafeAddressFromText "addr_test1qr2vfntpz92f9pawk8gs0fdmhtfe32pqcx0s8fuztxaw3p5pjay24kygaj4g8uevf89ewxzvsdc60wln8spzm2al059q8a9w3x"
  return $
    mustHaveOutput
      ( GYTxOut
          { gyTxOutAddress = targetAddr
          , gyTxOutValue = valueFromLovelace 100_000_000
          , gyTxOutDatum = Nothing
          , gyTxOutRefS = Nothing
          }
      )
      <> mustBeSignedBy pkh

-- -----------------------------------------------------------------------------
-- First bet
-- -----------------------------------------------------------------------------

-- | Run to call the `placeBet` operation.
runPlaceBet ::
  (VersionIsGreaterOrEqual v v, GYTxGameMonad m) =>
  -- | Script output reference
  GYTxOutRef ->
  BetRef v ->
  -- | Parameters
  BetRefParams ->
  -- | Bet guess
  OracleAnswerDatum ->
  -- | Bet value
  GYValue ->
  -- | Ref output with existing bets
  Maybe GYTxOutRef ->
  -- | User that plays bet
  User ->
  m GYTxId
runPlaceBet refScript betRef brp guess bet mPrevBets user = do
  gyLogDebug' "" $
    printf
      "placing a bet with guess %s and value %s"
      (show guess)
      (show bet)
  asUser user $ do
    addr <-
      maybeM
        (throwAppError $ someBackendError "No own addresses")
        pure
        $ listToMaybe <$> ownAddresses
    -- Call the operation
    skeleton <- placeBet refScript betRef brp guess bet addr mPrevBets
    submitBetTx betRef skeleton

firstBetTest' :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
firstBetTest' betRef =
  firstBetTest
    betRef
    betUntilDelta
    betRevealDelta
    (valueFromLovelace 200_000_000)
    (OracleAnswerDatum 3)
    (valueFromLovelace 20_000_000)

-- | Test for placing the first bet.
firstBetTest ::
  (VersionIsGreaterOrEqual v v, GYTxGameMonad m) =>
  BetRef v ->
  Integer ->
  Integer ->
  GYValue ->
  OracleAnswerDatum ->
  GYValue ->
  TestInfo ->
  m ()
firstBetTest betRef betUntil betReveal betStep dat bet (testWallets -> ws@Wallets {w1}) = do
  (brp, refScript) <- runDeployScript betRef betUntil betReveal betStep ws
  withWalletBalancesCheckSimple [w1 := valueNegate bet] $ do
    void $ runPlaceBet refScript betRef brp dat bet Nothing w1

-- -----------------------------------------------------------------------------
-- Multiple bets
-- -----------------------------------------------------------------------------

-- This is an alias for fields of `Wallet` datatype
type Wallet = Wallets -> User

-- This type represent a bet made by a wallet
type Bet = (Wallet, OracleAnswerDatum, GYValue)

multipleBetsTest :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
multipleBetsTest betRef TestInfo {..} =
  mkMultipleBetsTest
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
    testWallets

failingMultipleBetsTest :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
failingMultipleBetsTest betRef TestInfo {..} =
  mkMultipleBetsTest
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
      , valueFromLovelace 55_000_000
          <> valueSingleton testGoldAsset 1_000
      )
    ]
    testWallets

-- | A transaction that is only valid while betting is open can be built, but not one that is valid for one slot more.
lateBetTest :: (VersionIsGreaterOrEqual v v, GYTxGameMonad m) => BetRef v -> TestInfo -> m ()
lateBetTest betRef TestInfo {testWallets = ws@Wallets {w2 = user}} = do
  (brp, refScript) <- runDeployScript betRef 100 betRevealDelta (valueFromLovelace 10_000_000) ws
  runMultipleBets betRef brp refScript [(w1, OracleAnswerDatum 1, valueFromLovelace 10_000_000)] ws
  betRefAddr <- betRefAddress betRef brp
  GYUTxO {utxoRef} <- head . utxosToList <$> utxosAtAddress betRefAddr Nothing
  skeleton <- placeBet refScript betRef brp (OracleAnswerDatum 2) (valueFromLovelace 20_000_000) (userAddr user) $ Just utxoRef
  lastSlot <- enclosingSlotFromTime' . timeFromPlutus $ brpBetUntil brp
  let validUntil n = asUser user $ buildBetTx betRef skeleton {gytxInvalidAfter = Just $ unsafeAdvanceSlot lastSlot n}
  void $ validUntil 1
  mustBeRefused betRef "Must be before `BetUntil` time" $ validUntil 2

-- | Makes a test case for placing multiple bets.
mkMultipleBetsTest ::
  (VersionIsGreaterOrEqual v v, GYTxGameMonad m) =>
  BetRef v ->
  -- | Number of slots for betting
  Integer ->
  -- | Number of slots for revealing
  Integer ->
  -- | Bet step
  GYValue ->
  -- | List denoting the bets
  [Bet] ->
  -- | Wallets available
  Wallets ->
  m ()
mkMultipleBetsTest betRef betUntil betReveal betStep bets ws = do
  -- Deploy script
  (brp, refScript) <- runDeployScript betRef betUntil betReveal betStep ws
  -- Get the balance
  balanceBefore <- getBalance
  gyLogDebug' "" $ printf "balanceBeforeAllTheseOps: %s" (mconcat balanceBefore)
  -- Run operations
  runMultipleBets betRef brp refScript bets ws
  -- Get the balance again
  balanceAfter <- getBalance
  gyLogDebug' "" $ printf "balanceAfterAllTheseOps: %s" (mconcat balanceAfter)
  -- Check the difference
  verify $
    zip3
      walletsAndBets
      balanceBefore
      balanceAfter
 where
  -- \| Returns the balances for all wallets that play the game
  getBalance :: GYTxGameMonad m => m [GYValue]
  getBalance =
    traverse
      (\(wallet, _) -> queryBalances $ userAddresses' wallet)
      walletsAndBets

  -- \| Builds the list of wallets and their respective bets made.
  -- The idea here is that if we encounter a new wallet,
  -- i.e., wallet for whose we haven't yet computed value lost,
  -- we calculate the total once so we can ignore other entries
  -- for this wallet.
  -- FIXME: very ineffective, can be simplified drastically.
  walletsAndBets :: [(User, GYValue)]
  walletsAndBets = go bets Set.empty []
   where
    go [] _ acc = acc
    go allBets@((getWallet, _, _) : remBets) set acc =
      let wallet = getWallet ws
          addr = userAddr wallet
       in if Set.member addr set
            then go remBets set acc -- already summed
            else
              go
                remBets
                (Set.insert addr set)
                ((wallet := totalBets wallet allBets mempty) : acc)

    -- \| Recursive functions that sums all bets for the corresponding wallet.
    totalBets :: User -> [Bet] -> GYValue -> GYValue
    totalBets _ [] acc = acc
    totalBets wallet ((getWallet, _, bet) : remBets) acc =
      totalBets wallet remBets $
        if getWallet ws == wallet
          then acc <> valueNegate bet
          else acc

  -- \| Function to verify that the wallet indeed lost by /roughly/ the bet amount.
  -- We say /roughly/ as fees is assumed to be within (0, 1 ada].
  verify :: GYTxGameMonad m => [((User, GYValue), GYValue, GYValue)] -> m ()
  verify [] = return ()
  verify (((wallet, diff), vBefore, vAfter) : xs) =
    let vAfterWithoutFees = vBefore <> diff
        (expectedAdaWithoutFees, expectedOtherAssets) = valueSplitAda vAfterWithoutFees
        (actualAda, actualOtherAssets) = valueSplitAda vAfter
        threshold = 1_500_000 -- 1.5 ada
     in if expectedOtherAssets == actualOtherAssets
          && actualAda < expectedAdaWithoutFees
          && expectedAdaWithoutFees - threshold <= actualAda
          then verify xs
          else
            throwAppError . someBackendError . T.pack $
              printf
                "For wallet %s expected value (without fees) %s but actual is %s"
                (show $ userAddr wallet)
                (show vAfterWithoutFees)
                (show vAfter)

-- | Runner for multiple bets.
runMultipleBets ::
  (VersionIsGreaterOrEqual v v, GYTxGameMonad m) =>
  BetRef v ->
  BetRefParams ->
  -- | Reference script
  GYTxOutRef ->
  [Bet] ->
  Wallets ->
  m ()
runMultipleBets betRef brp refScript bets ws = go bets True
 where
  go [] _ = return ()
  go ((getWallet, dat, bet) : remBets) isFirst = do
    if isFirst
      then do
        gyLogInfo' "" "placing the first bet"
        void $ runPlaceBet refScript betRef brp dat bet Nothing (getWallet ws)
        go remBets False
      else do
        gyLogInfo' "" "placing a next bet"
        -- need to get previous bet utxo
        betRefAddr <- betRefAddress betRef brp
        GYUTxO {utxoRef} <- head . utxosToList <$> utxosAtAddress betRefAddr Nothing
        gyLogDebug' "" $ printf "previous bet utxo: %s" utxoRef
        void $ runPlaceBet refScript betRef brp dat bet (Just utxoRef) (getWallet ws)
        go remBets False

-- -----------------------------------------------------------------------------
-- Auxiliary runners
-- -----------------------------------------------------------------------------

-- | Runner to build and submit a transaction that deploys the reference script.
runDeployScript ::
  GYTxGameMonad m =>
  BetRef v ->
  -- | Bet Until slot
  Integer ->
  -- | Bet Reveal slot
  Integer ->
  -- | Bet step value
  GYValue ->
  Wallets ->
  m (BetRefParams, GYTxOutRef)
runDeployScript betRef betUntil betReveal betStep ws = do
  (params, script) <- mkScript betRef betUntil betReveal (userPkh $ oracle ws) betStep
  asUser (admin ws) $ do
    let sAddr = userAddr (holder ws)
    gyLogDebug' "" $ printf "Ref script storage addr: %s" (show sAddr)
    refScript <- addRefScript sAddr script
    gyLogDebug' "" $ printf "Ref script deployed, ref output is: %s" (show refScript)
    pure (params, refScript)
