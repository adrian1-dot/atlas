{-# LANGUAGE TemplateHaskell #-}

-- | Plutus V4 scripts that check what they are used for. The network must be past the Dijkstra hard fork.
module GeniusYield.Test.Privnet.PlutusV4 (
  plutusV4Tests,
) where

import Data.ByteString (ByteString)
import Data.Default (def)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import GeniusYield.Test.Privnet.Asserts (assertThrown)
import GeniusYield.Test.Privnet.Ctx
import GeniusYield.Test.Privnet.Setup
import GeniusYield.Test.Privnet.Stake.Utils (registerStakeCredentialSteps, resolveStakeAddress)
import GeniusYield.Transaction (GYCoinSelectionStrategy (..))
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
import GeniusYield.TxBuilder
import GeniusYield.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCaseSteps, (@?=))

plutusV4Tests :: Setup -> TestTree
plutusV4Tests setup =
  testGroup
    "Plutus V4 scripts that check what they are used for"
    [ test "each use of a script gets its own redeemer" $ \info ctx -> do
        let user = ctxUserF ctx
            scriptAddr = addressFromValidatorHash (ctxNetworkId ctx) $ scriptHash purposeScript
            stakeCred = GYCredentialByScript $ scriptHash purposeScript
            drep = GYCredentialByScript $ scriptHash purposeScript
            locked n = mustHaveOutput $ mkGYTxOut scriptAddr (valueFromLovelace 5_000_000) $ number n
            witness = GYTxBuildWitnessPlutusScript script . redeemer
            script = GYBuildPlutusScriptInlined purposeScript
        info "Two outputs to spend, a stake credential and a drep"
        prepared <-
          submit ctx user $
            locked 1
              <> locked 2
              <> mustHaveCertificate (mkStakeAddressRegistrationCertificate stakeCred $ witness 3)
              <> mustHaveCertificate (mkDRepRegistrationCertificate drep Nothing $ witness 3)
        info "Something to vote on"
        owner <- newTempUserCtx ctx user (valueFromLovelace 100_000_000) CreateUserConfig {cucGenerateCollateral = False, cucGenerateStakeKey = True}
        registerStakeCredentialSteps GYRandomImproveMultiAsset owner Nothing info ctx
        let anchor = GYAnchor (unsafeTextToUrl "https://www.geniusyield.co") $ hashAnchorData "we are awesome"
        proposed <-
          submit ctx user $
            mustHaveProposalProcedure
              GYProposalProcedurePB {propProcPBReturnAddr = resolveStakeAddress (ctxNetworkId ctx) owner Nothing, propProcPBGovAction = InfoAction, propProcPBAnchor = anchor}
              GYTxBuildWitnessKey
        -- The number in the datum is one more than the index of the output.
        let spend n r = mustHaveInput $ GYTxIn (txOutRefFromTuple (txBodyTxId prepared, n)) $ GYTxInWitnessScript script (Just $ number $ toInteger n + 1) $ redeemer r
            everythingElse =
              mustMint (GYBuildPlutusScript script) (redeemer 0) "purpose" 1
                <> mustHaveWithdrawal (GYTxWdrl (stakeAddressFromCredential (ctxNetworkId ctx) stakeCred) 0 $ witness 2)
                <> mustHaveCertificate (mkDRepUpdateCertificate drep (Just anchor) $ witness 3)
                <> mustHaveVotingProcedures (Map.singleton (DRepVoter drep) (witness 4, Map.singleton (GYGovActionId (txBodyTxId proposed) 0) $ GYVotingProcedure Yes Nothing))
                <> mustBeGuardedBy (GYBuildPlutusScript script) (redeemer 6)
        info "The redeemers of the two outputs are swapped"
        refused "wrong redeemer" $ build ctx user $ spend 0 12 <> spend 1 11 <> everythingElse
        body <- submit ctx user $ spend 0 11 <> spend 1 12 <> everythingElse
        info $ "All in the transaction " <> show (txBodyTxId body)
    , test "an order that a guard protects" $ \info ctx -> do
        let maker = ctxUser2 ctx
            taker = ctxUserF ctx
            price = 20_000_000
            offered = valueSingleton (GYToken (mintingPolicyId purposeScript) "order") 3
            guard' = GYBuildPlutusScript $ GYBuildPlutusScriptInlined paymentGuard
            wants = datumFromPlutusData (pubKeyHashToPlutus $ toPubKeyHash $ userPaymentPkh maker, price)
        _ <- submit ctx maker $ mustMint (GYBuildPlutusScript $ GYBuildPlutusScriptInlined purposeScript) (redeemer 0) "order" 3
        inner <- ctxRunBuilder ctx maker $ buildSubTxBody @'PlutusV4 offered mempty $ mustHaveTopLevelGuard $ GYTopLevelGuardPlutusScript (scriptHash paymentGuard) wants
        let order = signGYSubTxBody inner [userPaymentSKey maker]
            pay amount = mustHaveSubTx order <> mustHaveOutput (mkGYTxOutNoDatum (userAddr maker) $ valueFromLovelace amount) <> mustBeGuardedBy guard' unitRedeemer
        info "Paid too little"
        refused "not paid enough" $ build ctx taker $ pay $ price - 1
        makerBefore <- balance ctx maker
        body <- submit ctx taker $ pay price
        info $ "Taken by the transaction " <> show (txBodyTxId body)
        makerAfter <- balance ctx maker
        makerAfter `valueMinus` makerBefore @?= valueFromLovelace price `valueMinus` offered
    ]
 where
  test name act = testCaseSteps name $ \info -> withSetup info setup $ act info

  build :: Ctx -> User -> GYTxSkeleton 'PlutusV4 -> IO GYTxBody
  build ctx user = ctxRunBuilder ctx user . buildTxBodyWithExtraConfiguration def {gytxecEra = GYDijkstra}

  submit ctx user skeleton = do
    body <- build ctx user skeleton
    ctxRun ctx user $ signAndSubmitConfirmed_ body
    pure body

  -- The script says why.
  refused reason = assertThrown $ \case
    GYBuildTxException (GYBuildTxBodyErrorAutoBalance e) -> reason `isInfixOf` show e
    _anyOther -> False

  balance ctx user = foldMapUTxOs utxoValue <$> ctxRunQuery ctx (utxosAtAddress (userAddr user) Nothing)

  number :: Integer -> GYDatum
  number = datumFromPlutusData

  redeemer :: Integer -> GYRedeemer
  redeemer = redeemerFromPlutusData

-- | Only accepts the redeemer that says what it is used for.
purposeScript :: GYScript 'PlutusV4
purposeScript = fromBlueprint $(makeRelativeToProject "./data/compiled-scripts/purpose-script-v4.bp" >>= embedFile)

-- | Wants the payments that inner transactions ask for.
paymentGuard :: GYScript 'PlutusV4
paymentGuard = fromBlueprint $(makeRelativeToProject "./data/compiled-scripts/payment-guard-v4.bp" >>= embedFile)

fromBlueprint :: ByteString -> GYScript 'PlutusV4
fromBlueprint = either (error . ("unable to read the blueprint, " <>)) id . extractBlueprintValidator
