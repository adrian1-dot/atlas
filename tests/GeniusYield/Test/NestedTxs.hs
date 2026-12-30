-- | Transactions that carry others, as in CIP-0118.
module GeniusYield.Test.NestedTxs (
  nestedTxsTests,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.Plutus.ExUnits qualified as Ledger (ExUnits (..))
import Control.Exception (try)
import Control.Lens ((%~), (&), (.~), (^.))
import Control.Monad (forM_)
import Data.Bifunctor (first)
import Data.Default (def)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as Set
import GeniusYield.Providers.CacheMempool (splitTxsOutsModuloIns)
import GeniusYield.Test.GYTxBody
import GeniusYield.Test.TxBuilder (mockProviders, withParams)
import GeniusYield.Transaction
import GeniusYield.Transaction.BodyContent (utxosToExp)
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..), utxoToTxInDetailed)
import GeniusYield.Transaction.SubTx (subTxExecutionUnits)
import GeniusYield.TxBuilder
import GeniusYield.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

nestedTxsTests :: TestTree
nestedTxsTests =
  testGroup
    "Nested transactions"
    $ [ testCase ("An inner transaction leaves over what it should: " <> name <> ", " <> show strategy) $ do
          tx <- inner strategy wallet given wanted skeleton
          balanceOf wallet tx @?= given `valueMinus` wanted
          runBuilder bobAddress wallet (subTxBalance tx) >>= (@?= given `valueMinus` wanted)
          assertBool "It spends something" $ not $ null $ subTxTxIns tx
      | (name, wallet, given, wanted, skeleton) <-
          [ ("nothing", bobs [ada 10], mempty, mempty, mempty)
          , ("everything that the wallet has", bobs [ada 5], ada 5, mempty, mempty)
          , ("ada with change", bobs [ada 10], ada 5, mempty, mempty)
          , ("ada with less change than an output needs", bobs [ada 5, ada 5], valueFromLovelace 4_900_000, mempty, mempty)
          , ("a token for ada", bobs [token 3 <> ada 5], token 1, ada 10, mustHaveOutput $ payBob $ ada 10)
          , ("ada for a token", bobs [ada 50], ada 10, token 7, mustHaveOutput $ payBob $ token 7 <> ada 2)
          , ("minimum ada that others pay", bobs [ada 5], token 0, ada 1, mustHaveOutput $ payBob $ ada 1)
          , ("a minted token", bobs [ada 10], minted 2, mempty, mintV4 2)
          , ("a donation that others pay", bobs [ada 5], mempty, ada 3, mustHaveDonation 3_000_000)
          , ("a deposit that others pay", bobs [ada 5], mempty, ada 3, mustHaveDirectDeposit account 3_000_000)
          ]
      , strategy <- [minBound .. maxBound]
      ]
      <> [ testCase "An inner transaction can not leave over more than the wallet has" $
             expectError (\case GYBuildTxBalancingError (GYBalancingErrorInsufficientFunds _) -> True; _ -> False) $
               inner def (bobs [ada 5]) (ada 6) mempty mempty
         , testCase "An inner transaction can not carry others or look at the balances before the bundle" $ do
             tx <- inner def (bobs [ada 5]) mempty mempty mempty
             forM_ [mustHaveSubTx tx, mustHaveStartingAccountBalance account $ accountBalanceAtLeast 1] $
               expectError (\case GYBuildTxOnlyForOutermostTx -> True; _ -> False) . inner def (bobs [ada 5, ada 6]) mempty mempty
         , testCase "A top-level guard can not have two datums" $ do
             let guard datum = mustHaveTopLevelGuard $ GYTopLevelGuardPlutusScript (scriptHash alwaysSucceedsV4) $ datumFromPlutusData (datum :: Integer)
             tx <- inner def (bobs [ada 5]) mempty mempty $ guard 1 <> guard 1
             length (subTxTopLevelGuards tx) @?= 1
             expectError (\case GYBuildTxTopLevelGuardConflict _ _ -> True; _ -> False) $ inner def (bobs [ada 5]) mempty mempty $ guard 1 <> guard 2
         , testCase "Top-level guards of every kind" $ do
             let guards = [GYTopLevelGuardKey key, GYTopLevelGuardSimpleScript $ hashSimpleScript $ RequireAllOf [], GYTopLevelGuardPlutusScript (scriptHash alwaysSucceedsV4) unitDatum]
             tx <- inner def (bobs [ada 5]) mempty mempty $ foldMap mustHaveTopLevelGuard guards
             assertBool (show $ subTxTopLevelGuards tx) $ all (`elem` subTxTopLevelGuards tx) guards && length (subTxTopLevelGuards tx) == 3
         , testCase "A key that must sign is a guard" $ do
             tx <- inner def (bobs [ada 5]) mempty mempty $ mustBeSignedBy key
             length (Exp.bvGuards $ Exp.tvBody $ Exp.viewSignedSubTx $ subTxToApi tx) @?= 1
         , testCase "Serialisation and signatures" $ do
             skey1 <- generatePaymentSigningKey
             skey2 <- generatePaymentSigningKey
             body <- innerBody def (bobs [ada 5]) (ada 1) mempty mempty
             subTxBodyFromHex (subTxBodyToHex body) @?= Right body
             let tx = signGYSubTxBody body [skey1, skey2]
             subTxFromHex (subTxToHex tx) @?= Right tx
             signGYSubTx (signGYSubTxBody body [skey1]) [skey2] @?= tx
             subTxId tx @?= subTxId (unsignedSubTx body)
             signatures tx @?= 2
             signGYSubTxBody' body [GYSomeSigningKey skey1, GYSomeSigningKey skey2] @?= tx
             signGYSubTx' (signGYSubTxBody body [skey1]) [GYSomeSigningKey skey2] @?= tx
             subTxBodyFromHex (subTxToHex tx) @?= Right body
             -- As a wallet returns them.
             let returned = txWitFromLedger $ mempty & Ledger.addrTxWitsL @Ledger.ConwayEra .~ keyWitnesses (signGYSubTxBody body [skey2])
             appendWitnessGYSubTx returned (signGYSubTxBody body [skey1]) @?= tx
         , testCase "Copies of an inner transaction become one, with all signatures" $ do
             skey1 <- generatePaymentSigningKey
             skey2 <- generatePaymentSigningKey
             body <- innerBody def (bobs [ada 5]) (ada 1) mempty mempty
             other <- inner def (bobsFrom 10 [ada 6]) mempty mempty mempty
             let copy skey = signGYSubTxBody body [skey]
             carrier <- outer (bobs [ada 5] <> bobsFrom 10 [ada 6]) [copy skey1, other, copy skey2]
             txBodySubTxs carrier @?= [signGYSubTxBody body [skey1, skey2], other]
             either (const $ pure ()) (assertFailure . show) $ subTxFromHex "80"
         , testCase "The outer transaction takes what is left over, and pays what is missing" $ do
             alone <- outer (bobs [ada 50]) []
             forM_ [(ada 5, mempty), (mempty, ada 5), (token 2 <> ada 3, mempty), (ada 3, token 0 <> ada 1)] $ \(given, wanted) -> do
               let wallet = bobs [ada 50 <> token 2]
               tx <- inner def wallet given wanted mempty
               body <- outer wallet [tx]
               txBodySubTxs body @?= [tx]
               let change b = foldMapUTxOs utxoValue (txBodyUTxOs b) <> txBodyFeeValue b `valueMinus` foldMap spentValue (txBodyTxIns b)
                   spentValue ref = utxoValue $ fromJust $ utxosLookup ref alices
               change body `valueMinus` change alone @?= given `valueMinus` wanted
               assertBool "The fee covers the inner transaction" $ txBodyFee body > txBodyFee alone
         , testCase "The outer transaction does not spend what an inner one spends" $ do
             -- Both have the same wallet.
             tx <- runBuilder aliceAddress alices $ unsignedSubTx <$> buildSubTxBody @'PlutusV4 mempty mempty mempty
             body <- outerWith alices alices [tx] (mempty :: GYTxSkeleton 'PlutusV4)
             Set.size (Set.fromList $ txBodyAllTxIns body) @?= length (txBodyAllTxIns body)
         , testCase "The outer transaction needs an input of its own" $ do
             tx <- runBuilder aliceAddress oneUtxo $ unsignedSubTx <$> buildSubTxBody @'PlutusV4 mempty mempty mempty
             expectError (\case GYBuildTxBalancingError _ -> True; _ -> False) $ outerWith oneUtxo mempty [tx] (mempty :: GYTxSkeleton 'PlutusV4)
             forM_ [minBound .. maxBound] $ \strategy -> do
               rich <- inner def (bobs [ada 1_000]) (ada 1_000) mempty mempty
               body <- runBuilder aliceAddress (oneUtxo <> bobs [ada 1_000]) $ buildTxBodyWithStrategyAndExtraConfiguration @_ @'PlutusV4 strategy dijkstra $ mustHaveSubTx rich
               txBodyTxIns body @?= utxosRefs oneUtxo
         , testCase "The balance of an address includes the inner transactions" $ do
             tx <- inner def (bobs [ada 10]) (ada 5) mempty mempty
             body <- outer (bobs [ada 10]) [tx]
             let balanceFor addr = runGYTxQueryMonadIO GYTestnetPreprod (providersWith $ alices <> bobs [ada 10]) $ getTxBalance (fromJust $ addressToPubKeyHash addr) $ unsignedTx body
             balanceFor bobAddress >>= (@?= valueFromLovelace (-5_000_000))
             balanceFor aliceAddress >>= (@?= ada 5 `valueMinus` txBodyFeeValue body)
         , testCase "Certificates, withdrawals, votes, proposals, metadata and validity of an inner transaction" $ do
             let wallet = bobs [ada 1_000_000]
                 skeleton =
                   mustHaveCertificate (mkStakeAddressRegistrationCertificate accountCredential witnessV4)
                     <> mustHaveWithdrawal (GYTxWdrl account 3_000_000 witnessV4)
                     <> mustHaveVotingProcedures (Map.singleton (DRepVoter $ GYCredentialByScript $ scriptHash alwaysSucceedsV4) (witnessV4, Map.singleton (GYGovActionId mockTxId 0) $ GYVotingProcedure Yes Nothing))
                     <> mustHaveProposalProcedure (GYProposalProcedurePB account InfoAction $ GYAnchor {anchorUrl = unsafeTextToUrl "https://example.com", anchorDataHash = hashAnchorData "data"}) GYTxBuildWitnessKey
                     <> mustHaveTxMetadata (metadataMsg "A message")
                     <> isInvalidBefore (slotFromApi 10)
                     <> isInvalidAfter (slotFromApi 1_000)
                 deposit l = toInteger $ Api.unCoin $ feeDijkstraParams ^. l
             tx <- inner def wallet mempty mempty skeleton
             let content = Exp.tvBody $ Exp.viewSignedSubTx $ subTxToApi tx
             length (Exp.bvCertificates content) @?= 1
             map (\(_, amount) -> Api.unCoin amount) (Exp.bvWithdrawals content) @?= [3_000_000]
             Just (Exp.bvMetadata content) @?= (txMetadataToApi <$> metadataMsg "A message")
             subTxValidityRange tx @?= (Just $ slotFromApi 10, Just $ slotFromApi 1_000)
             foldMapUTxOs utxoValue (subTxUTxOs tx) @?= ada 1_000_003 `valueMinus` valueFromLovelace (deposit Ledger.ppKeyDepositL + deposit Ledger.ppGovActionDepositL)
             runBuilder bobAddress wallet (subTxBalance tx) >>= (@?= mempty)
             -- The certificate, the withdrawal and the vote.
             redeemerCount tx @?= 3
         , testCase "The deposit of a pool is paid once" $ do
             let register = mustHaveCertificate $ mkStakePoolRegistrationCertificate poolParams
                 poolDeposit = valueFromLovelace $ toInteger $ Api.unCoin $ feeDijkstraParams ^. Ledger.ppPoolDepositL
                 wallet = bobs [ada 1_000]
                 known = (providersWith wallet) {gyGetStakePools = pure $ Set.singleton $ stakePoolIdToApi $ poolId poolParams}
                 registerIn providers = unsignedSubTx <$> runGYTxBuilderMonadIO GYTestnetPreprod providers [bobAddress] bobAddress Nothing (buildSubTxBody @'PlutusV4 mempty mempty register)
             new <- registerIn $ providersWith wallet
             foldMapUTxOs utxoValue (subTxUTxOs new) @?= ada 1_000 `valueMinus` poolDeposit
             again <- registerIn known
             foldMapUTxOs utxoValue (subTxUTxOs again) @?= ada 1_000
             -- The wallet has less than the deposit.
             body <- outerWith oneUtxo wallet [new] (register :: GYTxSkeleton 'PlutusV4)
             foldMapUTxOs utxoValue (txBodyUTxOs body) <> txBodyFeeValue body @?= foldMapUTxOs utxoValue oneUtxo
         , testCase "The mappers of the configuration are used" $ do
             tx <-
               runBuilder bobAddress (bobs [ada 5]) $
                 unsignedSubTx
                   <$> buildSubTxBodyWithExtraConfiguration @'PlutusV4
                     def
                       { gytxecPreBodyContentMapper = const $ Exp.setTxValidityLowerBound 7
                       , gytxecPostBodyContentMapper = const $ Exp.setTxValidityUpperBound 77
                       }
                     mempty
                     mempty
                     mempty
             subTxValidityRange tx @?= (Just $ slotFromApi 7, Just $ slotFromApi 77)
         , testCase "A mapper can not give value away" $ do
             let wallet = bobs [ada 5, ada 6]
                 build config = fmap unsignedSubTx $ runBuilder bobAddress wallet $ buildSubTxBodyWithExtraConfiguration @'PlutusV4 config (ada 1) mempty $ mustHaveInput $ GYTxIn (head $ utxosRefs $ bobs [ada 5]) GYTxInWitnessKey
                 noOutputs :: Exp.TxBodyContent era -> Exp.TxBodyContent era
                 noOutputs = Exp.modTxOuts $ const []
                 addInput ref content = Exp.setTxIns (Exp.txIns content <> [(txOutRefToApi ref, Exp.AnyKeyWitnessPlaceholder)]) content
                 unknown = txOutRefFromTuple (mockTxId, 55)
             -- Before balancing, it is made up for.
             tx <- build def {gytxecPreBodyContentMapper = const $ Exp.setTxExtraKeyWits $ Exp.TxExtraKeyWitnesses [pubKeyHashToApi key]}
             runBuilder bobAddress wallet (subTxBalance tx) >>= (@?= ada 1)
             length (Exp.bvGuards $ Exp.tvBody $ Exp.viewSignedSubTx $ subTxToApi tx) @?= 1
             expectError (\case GYBuildTxSubTxBalanceChanged v -> v == ada 4; _ -> False) $ build def {gytxecPostBodyContentMapper = const noOutputs}
             forM_ [def {gytxecPreBodyContentMapper = const $ addInput unknown}, def {gytxecPostBodyContentMapper = const $ addInput unknown}] $
               expectError (\case GYBuildTxSubTxUnknownInput ref -> ref == unknown; _ -> False) . build
             let startingBalance :: Exp.TxBodyContent era -> Exp.TxBodyContent era
                 startingBalance = Exp.setTxStartingAccountBalanceIntervals $ Ledger.AccountBalanceIntervals $ Map.singleton (stakeAddressToLedger account) $ accountBalanceRangeToLedger $ accountBalanceAtLeast 1
             expectError (\case GYBuildTxOnlyForOutermostTx -> True; _ -> False) $ build def {gytxecPreBodyContentMapper = const startingBalance}
         , testCase "Copies of an inner transaction: one still has its script" $ do
             tx <- inner def (bobs [ada 5]) mempty mempty $ mustBeGuardedBy scriptV4 unitRedeemer
             let Exp.SignedSubTx ltx = subTxToApi tx
                 bare = subTxFromApi $ Exp.SignedSubTx $ ltx & Ledger.witsTxL . Ledger.scriptTxWitsL .~ mempty
             mergeSubTxs [bare, tx] @?= [tx]
             mergeSubTxs [tx, bare] @?= [tx]
         , testCase "The input mapper is used for the inputs of an inner transaction" $ do
             let wallet = utxosFromUTxO referenceUtxo {utxoAddress = v4Address, utxoRefScript = Nothing}
                 mapper utxo = utxoToTxInDetailed utxo $ GYTxInWitnessScript (GYBuildPlutusScriptInlined alwaysSucceedsV4) Nothing unitRedeemer
             tx <- unsignedSubTx <$> runBuilder v4Address wallet (buildSubTxBodyWithExtraConfiguration @'PlutusV4 def {gytxecUtxoInputMapper = mapper} (ada 1) mempty mempty)
             redeemerCount tx @?= 1
             runBuilder v4Address wallet (subTxBalance tx) >>= (@?= ada 1)
         , testCase "The limits for budgets and size" $ do
             let scripts = mintV4 1 <> mustBeGuardedBy scriptV4 unitRedeemer
                 wallet = bobs [ada 5] <> bobsFrom 10 [ada 6]
                 build limits skeleton = fmap unsignedSubTx $ runWith (feeDijkstraParams & limits) bobAddress wallet $ buildSubTxBody @'PlutusV4 mempty mempty skeleton
                 memoryOf tx = let Ledger.ExUnits memory _ = foldMap snd (redeemersOf tx) in memory
                 limitMemory memory = Ledger.ppMaxTxExUnitsL %~ \(Ledger.ExUnits _ steps) -> Ledger.ExUnits memory steps
             both <- build id scripts
             _ <- build (limitMemory $ memoryOf both) scripts
             expectError (\case GYBuildTxExUnitsTooBig _ _ -> True; _ -> False) $ build (limitMemory $ memoryOf both - 1) scripts
             expectError (\case GYBuildTxSizeTooBig _ _ -> True; _ -> False) $ build (Ledger.ppMaxTxSizeL .~ 100) mempty
             -- The limit counts for the whole bundle.
             let half n = inner def (bobsFrom n [ada 5]) mempty mempty $ mustBeGuardedBy scriptV4 unitRedeemer
                 bundle limits txs = runWith (feeDijkstraParams & limits) aliceAddress (alices <> bobs [ada 5] <> bobsFrom 10 [ada 5]) $ buildTxBodyWithExtraConfiguration @'PlutusV4 dijkstra $ foldMap mustHaveSubTx txs
             halves <- mapM half [0, 10]
             let memory = sum $ map memoryOf halves
             _ <- bundle (limitMemory memory) halves
             expectError (\case GYBuildTxExUnitsTooBig _ _ -> True; _ -> False) $ bundle (limitMemory $ memory - 1) halves
         , testCase "A redeemer whose script is missing" $ do
             let wallet = bobs [ada 5]
                 providers = providersWith wallet
             tx <- inner def wallet mempty mempty $ mustBeGuardedBy scriptV4 unitRedeemer
             ss <- gyGetSystemStart providers
             eh <- gyGetEraHistory providers
             let Exp.SignedSubTx ltx = subTxToApi tx
                 budgetsOf = subTxExecutionUnits ss eh feeDijkstraParams (fromJust $ utxosToExp @Exp.DijkstraEra wallet) . Exp.UnsignedSubTx
             fmap Map.size (first show $ budgetsOf ltx) @?= Right 1
             case budgetsOf $ ltx & Ledger.witsTxL . Ledger.scriptTxWitsL .~ mempty of
               Left (Exp.TxBodyScriptExecutionError [(_, Api.ScriptErrorRedeemerPointsToUnknownScriptHash _)]) -> pure ()
               other -> assertFailure $ "Unexpected: " <> show other
         , testCase "A UTxO for the fee, next to an inner transaction" $ do
             forM_ [(ada 5, mempty), (mempty, ada 5)] $ \(given, wanted) -> do
               tx <- inner def (bobs [ada 50]) given wanted mempty
               let feeUtxo = GYUTxO (txOutRefFromTuple (mockTxId, 77)) aliceAddress (ada 7) GYOutDatumNone Nothing
               body <- runBuilder aliceAddress (alices <> bobs [ada 50]) $ buildTxBodyWithExtraConfiguration @'PlutusV4 dijkstra {gytxecFeeUtxo = Just feeUtxo} $ mustHaveSubTx tx
               assertBool "The fee UTxO is spent" $ utxoRef feeUtxo `elem` txBodyTxIns body
               let spent = foldMapUTxOs utxoValue $ filterUTxOs ((`elem` txBodyTxIns body) . utxoRef) $ alices <> utxosFromUTxO feeUtxo
                   created = utxoValue <$> utxosToList (txBodyUTxOs body)
               mconcat created <> txBodyFeeValue body `valueMinus` spent @?= given `valueMinus` wanted
               assertBool "What is left of the fee UTxO is an output" $ (ada 7 `valueMinus` txBodyFeeValue body) `elem` created
         , testCase "What the provider does not know" $ do
             tx <- inner def (bobs [ada 5]) mempty mempty mempty
             try (outer mempty [tx]) >>= \case
               Left (GYQueryUTxOException (GYNoUtxoAtRef ref)) -> [ref] @?= subTxTxIns tx
               other -> assertFailure $ "Unexpected: " <> show other
             expectError (\case GYBuildTxDijkstraParametersMissing -> True; _ -> False) $
               runGYTxBuilderMonadIO GYTestnetPreprod (mockProviders id $ bobs [ada 5]) [bobAddress] bobAddress Nothing $
                 buildSubTxBody @'PlutusV4 mempty mempty mempty
             -- The format is reported first.
             expectError (\case GYBuildTxDijkstraFormatNeeded -> True; _ -> False) $
               runGYTxBuilderMonadIO GYTestnetPreprod (mockProviders id $ alices <> bobs [ada 5]) [aliceAddress] aliceAddress Nothing $
                 buildTxBody @'PlutusV2 $
                   mustHaveSubTx tx
         , testCase "Collateral is for all scripts of the bundle" $ do
             plain <- inner def (bobs [ada 5]) mempty mempty mempty
             plutus <- inner def (bobsFrom 10 [ada 6]) mempty mempty $ mintV4 1 <> mustHaveOutput (payBob $ minted 1 <> ada 2)
             forM_ [([], 0), ([plain], 0), ([plutus], 1), ([plain, plutus], 1)] $ \(txs, expected) -> do
               body <- outer (bobs [ada 5] <> bobsFrom 10 [ada 6]) txs
               Set.size (txBodyCollateral body) @?= expected
         , testCase "The mempool includes what inner transactions spend and create" $ do
             tx <- inner def (bobs [ada 10]) (ada 5) mempty mempty
             body <- outer (bobs [ada 10]) [tx]
             let created = Map.keysSet $ splitTxsOutsModuloIns [unsignedTx body]
             created @?= Set.fromList (utxosRefs (txBodyUTxOs body) <> utxosRefs (subTxUTxOs tx))
             txBodyAllTxIns body @?= txBodyTxIns body <> subTxTxIns tx
         , testCase "Inner transactions keep their order, and each is there once" $ do
             let wallet n = bobsFrom n [ada 10]
             txs <- mapM (\n -> inner def (wallet n) mempty mempty mempty) [30, 10, 20]
             body <- outer (foldMap wallet [10, 20, 30]) $ txs <> take 1 txs
             txBodySubTxs body @?= txs
         , testCase "A script that another part carries is in no witnesses" $ do
             let mint = mintV4 1 <> mustHaveOutput (payBob $ minted 1 <> ada 2)
                 carrier = mustHaveRefInput $ utxoRef referenceUtxo
                 wallet = bobs [ada 10] <> bobsFrom 10 [ada 11] <> utxosFromUTxO referenceUtxo
             inlined <- inner def (bobs [ada 10]) mempty mempty mint
             innerScripts inlined @?= 1
             carrying <- inner def (bobsFrom 10 [ada 11] <> utxosFromUTxO referenceUtxo) mempty mempty carrier
             outerCarries <- outerWith alices wallet [inlined] carrier
             innerCarries <- outer wallet [inlined, carrying]
             forM_ [outerCarries, innerCarries] $ \body -> do
               map innerScripts (txBodySubTxs body) @?= (0 <$ txBodySubTxs body)
               map subTxId (take 1 $ txBodySubTxs body) @?= [subTxId inlined]
             alone <- outer wallet [inlined]
             txBodySubTxs alone @?= [inlined]
         , testCase "Next to a V3 script, the outer transaction must balance on its own" $ do
             let build given = do
                   tx <- inner def (bobs [ada 10]) given mempty mempty
                   outerWith alices (bobs [ada 10]) [tx] $ mustMint @'PlutusV3 (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV3) unitRedeemer "V3" 1
             _ <- build mempty
             expectError (\case GYBuildTxBodyErrorAutoBalance e -> "LegacyTopLevelBalance" `isPartOf` show e; _ -> False) $ build $ ada 5
         , testCase "The Conway format can not carry others" $ do
             tx <- inner def (bobs [ada 10]) mempty mempty mempty
             expectError (\case GYBuildTxDijkstraFormatNeeded -> True; _ -> False) $
               runBuilder aliceAddress (alices <> bobs [ada 10]) $
                 buildTxBody $
                   mustHaveSubTx @'PlutusV2 tx
         , testCase "A rebuilt bundle has the same bytes" $ do
             tx <- inner def (bobs [ada 10]) (ada 5) mempty $ mintV4 1 <> mustHaveOutput (payBob $ minted 1 <> ada 2) <> mustHaveTopLevelGuard (GYTopLevelGuardPlutusScript (scriptHash alwaysSucceedsV4) unitDatum)
             -- The script of the guard is in the inner transaction as well.
             body <-
               outerWith alices (bobs [ada 10]) [tx] $
                 mustBeGuardedBy @'PlutusV4 (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV4) unitRedeemer
                   <> mustHaveTopLevelGuard (GYTopLevelGuardKey key)
                   <> mustBeSignedBy key
                   <> mustHaveStartingAccountBalance account (accountBalanceBelow 7)
             rebuildsTheSameBytes (alices <> bobs [ada 10]) body
         , testCase "A rebuilt bundle: a script and a datum that belong to the inner transaction" $ do
             let wallet = bobs [ada 10] <> utxosFromUTxO referenceUtxo
                 datum = datumFromPlutusData (42 :: Integer)
                 datumHash = Ledger.hashData $ Api.toAlonzoData @(LedgerEra Exp.DijkstraEra) $ datumToApi' datum
                 addDatum :: Exp.Era era -> Exp.TxBodyContent (LedgerEra era) -> Exp.TxBodyContent (LedgerEra era)
                 addDatum era = Exp.obtainCommonConstraints era $ Exp.setTxSupplementalDatums $ Map.singleton datumHash $ Api.toAlonzoData $ datumToApi' datum
             tx <- inner def wallet mempty mempty $ mustHaveRefInput (utxoRef referenceUtxo) <> mustHaveOutput (mkGYTxOut bobAddress (ada 3) datum)
             body <- runBuilder aliceAddress (alices <> wallet) $ buildTxBodyWithExtraConfiguration dijkstra {gytxecPreBodyContentMapper = addDatum} $ mustHaveSubTx tx <> mintV4 1
             rebuildsTheSameBytes (alices <> wallet) body
         ]
 where
  rebuildsTheSameBytes :: GYUTxOs -> GYTxBody -> Assertion
  rebuildsTheSameBytes known body = do
    (GYTxBodyContent era content, utxos) <- runGYTxQueryMonadIO GYTestnetPreprod (providersWith known) $ obtainTxBodyContentBuildTx' body
    assertBool "The inputs of the inner transaction are returned" $ all (`elem` utxosRefs utxos) $ txBodyAllTxIns body
    case Exp.makeUnsignedTx era content of
      Left e -> assertFailure $ show e
      Right (Exp.UnsignedTx ltx) -> txToHex (GYTx era $ Exp.obtainCommonConstraints era $ Api.ShelleyTx (Api.convert era) ltx) @?= txToHex (unsignedTx body)

  poolParams =
    GYPoolParams
      { poolId = fromPubKeyHash key
      , poolVrf = either (error . show) id $ vrfVerKeyHashFromRawBytesHex "e132b26f3af1bd2a3d6af837ab09a60742625726415a29ca60d4778ff93da74e"
      , poolPledge = 0
      , poolCost = 340_000_000
      , poolMargin = minBound
      , poolRewardAccount = account
      , poolOwners = mempty
      , poolRelays = []
      , poolMetadata = Nothing
      }

  key = fromJust $ addressToPubKeyHash bobAddress
  isPartOf part whole = any ((== part) . take (length part)) $ takeWhile (not . null) $ iterate (drop 1) whole

aliceAddress, bobAddress :: GYAddress
aliceAddress = mockChangeAddress
bobAddress = mockOutAddress

alices :: GYUTxOs
alices = buildOwnUtxos [ada 100, ada 90, ada 80]

-- | A wallet with nothing else.
oneUtxo :: GYUTxOs
oneUtxo = buildOwnUtxos [ada 10]

-- | The wallet of who makes the inner transactions.
bobs :: [GYValue] -> GYUTxOs
bobs = bobsFrom 0

bobsFrom :: Integer -> [GYValue] -> GYUTxOs
bobsFrom n values = utxosFromList [GYUTxO (txOutRefFromTuple (bobsTxId, i)) bobAddress value GYOutDatumNone Nothing | (i, value) <- zip [fromInteger n ..] values]
 where
  bobsTxId = "4293386fef391299c9886dc0ef3e8676cbdbc2c9f2773507f1f838e00043a180"

referenceUtxo :: GYUTxO
referenceUtxo = GYUTxO (txOutRefFromTuple (mockTxId, 99)) v4Address (ada 20) GYOutDatumNone $ Just $ GYPlutusScript alwaysSucceedsV4

v4Address :: GYAddress
v4Address = addressFromValidatorHash GYTestnetPreprod $ scriptHash alwaysSucceedsV4

ada :: Integer -> GYValue
ada = valueFromLovelace . (* 1_000_000)

token, minted :: Integer -> GYValue
token = valueSingleton $ GYToken "005eaf690cba88f441494e42f5edce9bd7f595c56f99687e2fa0aad4" "A"
minted = valueSingleton $ GYToken (mintingPolicyId alwaysSucceedsV4) "V4"

mintV4 :: Integer -> GYTxSkeleton 'PlutusV4
mintV4 = mustMint scriptV4 unitRedeemer "V4"

payBob :: GYValue -> GYTxOut v
payBob = mkGYTxOutNoDatum bobAddress

scriptV4 :: GYBuildScript 'PlutusV4
scriptV4 = GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV4

witnessV4 :: GYTxBuildWitness 'PlutusV4
witnessV4 = GYTxBuildWitnessPlutusScript (GYBuildPlutusScriptInlined alwaysSucceedsV4) unitRedeemer

account :: GYStakeAddress
account = stakeAddressFromCredential GYTestnetPreprod accountCredential

accountCredential :: GYStakeCredential
accountCredential = GYStakeCredentialByScript $ scriptHash alwaysSucceedsV4

dijkstra :: GYTxExtraConfiguration v
dijkstra = def {gytxecEra = GYDijkstra}

providersWith :: GYUTxOs -> GYProviders
providersWith = withParams (DijkstraProtocolParameters feeDijkstraParams) . mockProviders id

runBuilder :: GYAddress -> GYUTxOs -> GYTxBuilderMonadIO a -> IO a
runBuilder = runWith feeDijkstraParams

runWith :: Ledger.PParams Ledger.DijkstraEra -> GYAddress -> GYUTxOs -> GYTxBuilderMonadIO a -> IO a
runWith params addr utxos = runGYTxBuilderMonadIO GYTestnetPreprod (withParams (DijkstraProtocolParameters params) $ mockProviders id utxos) [addr] addr Nothing

innerBody :: GYCoinSelectionStrategy -> GYUTxOs -> GYValue -> GYValue -> GYTxSkeleton 'PlutusV4 -> IO GYSubTxBody
innerBody strategy wallet given wanted = runBuilder bobAddress wallet . buildSubTxBodyWithStrategy strategy given wanted

inner :: GYCoinSelectionStrategy -> GYUTxOs -> GYValue -> GYValue -> GYTxSkeleton 'PlutusV4 -> IO GYSubTx
inner strategy wallet given wanted = fmap unsignedSubTx . innerBody strategy wallet given wanted

outer :: GYUTxOs -> [GYSubTx] -> IO GYTxBody
outer others txs = outerWith alices others txs (mempty :: GYTxSkeleton 'PlutusV4)

outerWith :: GYUTxOs -> GYUTxOs -> [GYSubTx] -> GYTxSkeleton v -> IO GYTxBody
outerWith wallet others txs skeleton =
  runBuilder aliceAddress (wallet <> others) $
    buildTxBodyWithExtraConfiguration dijkstra $
      foldMap mustHaveSubTx txs <> skeleton

-- | What the inner transaction leaves over: inputs and minted tokens, less the outputs, donation and deposits.
balanceOf :: GYUTxOs -> GYSubTx -> GYValue
balanceOf wallet tx =
  foldMap (utxoValue . fromJust . (`utxosLookup` wallet)) (subTxTxIns tx)
    <> subTxMintValue tx `valueMinus` (foldMapUTxOs utxoValue (subTxUTxOs tx) <> valueFromLovelace (donated + deposited))
 where
  body = Exp.tvBody $ Exp.viewSignedSubTx $ subTxToApi tx
  donated = Api.unCoin $ Exp.bvTreasuryDonation body
  deposited = sum $ Api.unCoin <$> Ledger.unDirectDeposits (Exp.bvDirectDeposits body)

innerScripts, signatures :: GYSubTx -> Int
innerScripts (subTxToApi -> Exp.SignedSubTx tx) = Map.size $ tx ^. Ledger.witsTxL . Ledger.scriptTxWitsL
signatures = Set.size . keyWitnesses

keyWitnesses :: GYSubTx -> Set (Ledger.WitVKey Ledger.Witness)
keyWitnesses (subTxToApi -> Exp.SignedSubTx tx) = tx ^. Ledger.witsTxL . Ledger.addrTxWitsL

redeemerCount :: GYSubTx -> Int
redeemerCount = length . redeemersOf

-- | The redeemers and budgets.
redeemersOf :: GYSubTx -> [(Ledger.Data Ledger.DijkstraEra, Ledger.ExUnits)]
redeemersOf (subTxToApi -> Exp.SignedSubTx tx) = Map.elems $ Ledger.unRedeemers $ tx ^. Ledger.witsTxL . Ledger.rdmrsTxWitsL

expectError :: (GYBuildTxError -> Bool) -> IO a -> Assertion
expectError expected action =
  try action >>= \case
    Left (GYBuildTxException e) | expected e -> pure ()
    Left e -> assertFailure $ "Unexpected error: " <> show e
    Right _ -> assertFailure "Expected an error"
