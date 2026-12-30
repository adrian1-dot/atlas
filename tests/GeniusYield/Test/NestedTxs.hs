-- | Transactions that carry others, as in CIP-0118.
module GeniusYield.Test.NestedTxs (
  nestedTxsTests,
) where

import Cardano.Api qualified as Api
import Cardano.Api.Experimental qualified as Exp
import Cardano.Ledger.Api qualified as Ledger
import Control.Exception (try)
import Control.Lens ((^.))
import Control.Monad (forM_)
import Data.Default (def)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import GeniusYield.Providers.CacheMempool (splitTxsOutsModuloIns)
import GeniusYield.Test.GYTxBody
import GeniusYield.Test.TxBuilder (mockProviders, withParams)
import GeniusYield.Transaction
import GeniusYield.Transaction.Common (GYTxExtraConfiguration (..))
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
                  <> mustHaveStartingAccountBalance account (accountBalanceBelow 7)
            (GYTxBodyContent era content, utxos) <- runGYTxQueryMonadIO GYTestnetPreprod (providersWith $ alices <> bobs [ada 10]) $ obtainTxBodyContentBuildTx' body
            assertBool "The inputs of the inner transaction are returned" $ all (`elem` utxosRefs utxos) $ txBodyAllTxIns body
            case Exp.makeUnsignedTx era content of
              Left e -> assertFailure $ show e
              Right (Exp.UnsignedTx ltx) -> txToHex (GYTx era $ Exp.obtainCommonConstraints era $ Api.ShelleyTx (Api.convert era) ltx) @?= txToHex (unsignedTx body)
         ]
 where
  key = fromJust $ addressToPubKeyHash bobAddress
  isPartOf part whole = any ((== part) . take (length part)) $ takeWhile (not . null) $ iterate (drop 1) whole

aliceAddress, bobAddress :: GYAddress
aliceAddress = mockChangeAddress
bobAddress = mockOutAddress

alices :: GYUTxOs
alices = buildOwnUtxos [ada 100, ada 90, ada 80]

-- | The wallet of who makes the inner transactions.
bobs :: [GYValue] -> GYUTxOs
bobs = bobsFrom 0

bobsFrom :: Integer -> [GYValue] -> GYUTxOs
bobsFrom n values = utxosFromList [GYUTxO (txOutRefFromTuple (bobsTxId, i)) bobAddress value GYOutDatumNone Nothing | (i, value) <- zip [fromInteger n ..] values]
 where
  bobsTxId = "4293386fef391299c9886dc0ef3e8676cbdbc2c9f2773507f1f838e00043a180"

referenceUtxo :: GYUTxO
referenceUtxo = GYUTxO (txOutRefFromTuple (mockTxId, 99)) mockScriptAddress (ada 20) GYOutDatumNone $ Just $ GYPlutusScript alwaysSucceedsV4
 where
  mockScriptAddress = addressFromValidatorHash GYTestnetPreprod $ scriptHash alwaysSucceedsV4

ada :: Integer -> GYValue
ada = valueFromLovelace . (* 1_000_000)

token, minted :: Integer -> GYValue
token = valueSingleton $ GYToken "005eaf690cba88f441494e42f5edce9bd7f595c56f99687e2fa0aad4" "A"
minted = valueSingleton $ GYToken (mintingPolicyId alwaysSucceedsV4) "V4"

mintV4 :: Integer -> GYTxSkeleton 'PlutusV4
mintV4 = mustMint (GYBuildPlutusScript $ GYBuildPlutusScriptInlined alwaysSucceedsV4) unitRedeemer "V4"

payBob :: GYValue -> GYTxOut v
payBob = mkGYTxOutNoDatum bobAddress

account :: GYStakeAddress
account = stakeAddressFromCredential GYTestnetPreprod $ GYStakeCredentialByScript $ scriptHash alwaysSucceedsV4

providersWith :: GYUTxOs -> GYProviders
providersWith = withParams (DijkstraProtocolParameters feeDijkstraParams) . mockProviders id

runBuilder :: GYAddress -> GYUTxOs -> GYTxBuilderMonadIO a -> IO a
runBuilder addr utxos = runGYTxBuilderMonadIO GYTestnetPreprod (providersWith utxos) [addr] addr Nothing

innerBody :: GYCoinSelectionStrategy -> GYUTxOs -> GYValue -> GYValue -> GYTxSkeleton 'PlutusV4 -> IO GYSubTxBody
innerBody strategy wallet given wanted = runBuilder bobAddress wallet . buildSubTxBodyWithStrategy strategy given wanted

inner :: GYCoinSelectionStrategy -> GYUTxOs -> GYValue -> GYValue -> GYTxSkeleton 'PlutusV4 -> IO GYSubTx
inner strategy wallet given wanted = fmap unsignedSubTx . innerBody strategy wallet given wanted

outer :: GYUTxOs -> [GYSubTx] -> IO GYTxBody
outer others txs = outerWith alices others txs (mempty :: GYTxSkeleton 'PlutusV4)

outerWith :: GYUTxOs -> GYUTxOs -> [GYSubTx] -> GYTxSkeleton v -> IO GYTxBody
outerWith wallet others txs skeleton =
  runBuilder aliceAddress (wallet <> others) $
    buildTxBodyWithExtraConfiguration def {gytxecEra = GYDijkstra} $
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
signatures (subTxToApi -> Exp.SignedSubTx tx) = Set.size $ tx ^. Ledger.witsTxL . Ledger.addrTxWitsL

expectError :: (GYBuildTxError -> Bool) -> IO a -> Assertion
expectError expected action =
  try action >>= \case
    Left (GYBuildTxException e) | expected e -> pure ()
    Left e -> assertFailure $ "Unexpected error: " <> show e
    Right _ -> assertFailure "Expected an error"
