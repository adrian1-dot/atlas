{-# LANGUAGE TemplateHaskell #-}

-- | The bet next to another Plutus V4 script. Each of them only accepts its own redeemer.
module GeniusYield.Test.Unified.BetRef.Combined (
  combinedTests,
) where

import Data.FileEmbed
import GeniusYield.Imports
import GeniusYield.OnChain.BetRef.Types
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Test.Unified.BetRef.Operations
import GeniusYield.Test.Unified.BetRef.PlaceBet
import GeniusYield.Test.Utils
import GeniusYield.TxBuilder
import GeniusYield.Types
import PlutusLedgerApi.V1 qualified as V1
import PlutusLedgerApi.V4 qualified as V4
import Test.Tasty (TestTree, testGroup)

combinedTests :: Setup -> TestTree
combinedTests setup =
  testGroup
    "Next to another script"
    [ mkPrivnetTestFor "A bet and a mint in one transaction" setup $ \TestInfo {testWallets = ws} -> do
        bet <- nextBet ws
        (token, mint) <- mintBy amount $ w2 ws
        withWalletBalancesCheckSimple [w2 ws := token <> valueNegate stake]
          . asUser (w2 ws)
          $ submit
          $ bet <> mint
    , mkPrivnetTestFor "A mint with another redeemer is refused" setup $
        mustBeRefused betRefV4 "wrong redeemer" . \TestInfo {testWallets = ws} -> do
          bet <- nextBet ws
          (_, mint) <- mintBy (amount + 1) $ w2 ws
          asUser (w2 ws) $ submit $ bet <> mint
    , mkPrivnetTestFor "A bet in a transaction that a script guards" setup $ \TestInfo {testWallets = ws} -> do
        bet <- nextBet ws
        withWalletBalancesCheckSimple [w2 ws := valueNegate stake]
          . asUser (w2 ws)
          $ submit
          $ bet <> mustBeGuardedBy (GYBuildPlutusScript $ GYBuildPlutusScriptInlined paymentGuard) unitRedeemer
    , mkPrivnetTestFor "A bet inside of a transaction that mints" setup $ \TestInfo {testWallets = ws} -> do
        bet <- nextBet ws
        inner <- asUser (w2 ws) $ buildSubTxBody mempty mempty bet
        (token, mint) <- mintBy amount $ w3 ws
        withWalletBalancesCheckSimple [w2 ws := valueNegate stake, w3 ws := token]
          . asUser (w3 ws)
          $ submit
          $ mustHaveSubTx (signGYSubTxBody inner [userPaymentSKey $ w2 ws]) <> mint
    ]
 where
  amount = 5
  stake = valueFromLovelace 20_000_000

  submit :: GYTxMonad m => GYTxSkeleton 'PlutusV4 -> m ()
  submit = void . submitBetTx betRefV4

  -- The second bet, by the second wallet.
  nextBet :: GYTxGameMonad m => Wallets -> m (GYTxSkeleton 'PlutusV4)
  nextBet ws = do
    (brp, refScript) <- runDeployScript betRefV4 betUntilDelta betRevealDelta (valueFromLovelace 10_000_000) ws
    runMultipleBets betRefV4 brp refScript [(w1, OracleAnswerDatum 1, valueFromLovelace 10_000_000)] ws
    addr <- betRefAddress betRefV4 brp
    GYUTxO {utxoRef} <- head . utxosToList <$> utxosAtAddress addr Nothing
    placeBet refScript betRefV4 brp (OracleAnswerDatum 2) stake (userAddr $ w2 ws) $ Just utxoRef

  -- What is minted, and how. The policy wants the amount as redeemer, and spends the largest output of the user.
  mintBy :: GYTxGameMonad m => Integer -> User -> m (GYValue, GYTxSkeleton 'PlutusV4)
  mintBy redeemer user = do
    owned <- utxosToList <$> utxosAtAddress (userAddr user) Nothing
    let ref = utxoRef $ maximumBy (compare `on` (fst . valueSplitAda . utxoValue)) owned
        policy = testTokenPolicyV4 amount "V4" ref
    pure
      ( valueSingleton (GYToken (mintingPolicyId policy) "V4") amount
      , mustHaveInput (GYTxIn ref GYTxInWitnessKey)
          <> mustMint (GYBuildPlutusScript $ GYBuildPlutusScriptInlined policy) (redeemerFromPlutusData redeemer) "V4" amount
      )

-- | Accepts every transaction in which nobody asks for a payment.
paymentGuard :: GYScript 'PlutusV4
paymentGuard =
  either (error . ("unable to read the payment guard, " <>)) id $
    extractBlueprintValidator $(makeRelativeToProject "./data/compiled-scripts/payment-guard-v4.bp" >>= embedFile)

testTokenPolicyV4 :: Integer -> GYTokenName -> GYTxOutRef -> GYScript 'PlutusV4
testTokenPolicyV4 amount name ref =
  let fileBS = $(makeRelativeToProject "./data/compiled-scripts/test-token-policy-v4.bp" >>= embedFile)
      V1.TxOutRef (V1.TxId txId) ix = txOutRefToPlutus ref
   in case extractBlueprintValidator fileBS of
        Left e -> error $ "unable to read test token policy for Plutus V4, " <> e
        Right s -> s `applyParam` amount `applyParam` tokenNameToPlutus name `applyParam` V4.TxOutRef (V4.TxId txId) ix
