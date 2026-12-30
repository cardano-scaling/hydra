{-# LANGUAGE AllowAmbiguousTypes #-}
-- The legacy API is used only as an independent encoding oracle in migration tests.
{-# OPTIONS_GHC -Wno-deprecations #-}

module Hydra.Ledger.CardanoSpec where

import Hydra.Cardano.Api hiding (utxoFromTx)
import Hydra.Prelude hiding (toList)
import Test.Hydra.Prelude

import Cardano.Api qualified as Legacy
import Cardano.Api.Byron qualified as Byron
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Binary (decodeFull', serialize')
import Cardano.Ledger.Alonzo.Tx (hashScriptIntegrity, mkScriptIntegrity)
import Cardano.Ledger.Alonzo.TxWits (Redeemers (..))
import Cardano.Ledger.Api (ensureMinCoinTxOut)
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.Conway (ApplyTxError (ConwayApplyTxError))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx))
import Cardano.Ledger.Plutus qualified as Plutus
import Cardano.Ledger.Shelley.API.Mempool qualified as Ledger
import Cardano.Ledger.Shelley.LedgerState qualified as Ledger
import Cardano.Slotting.EpochInfo (EpochInfo, epochInfoSlotToRelativeTime, fixedEpochInfo, hoistEpochInfo)
import Cardano.Slotting.Time (RelativeTime (..), mkSlotLength)
import Control.Lens ((.~), (^.))
import Control.Monad (foldM)
import Data.Aeson (eitherDecode, encode)
import Data.Aeson qualified as Aeson
import Data.Aeson.Lens (key)
import Data.Aeson.Types (parseEither)
import Data.ByteString qualified as BS
import Data.Default (def)
import Data.Map.Strict qualified as Map
import Data.SOP.NonEmpty (NonEmpty (NonEmptyCons, NonEmptyOne))
import Data.Secret (mkSecret)
import Data.Set qualified as Set
import Data.Text (isInfixOf, unpack)
import GHC.IsList (IsList (..))
import Hydra.Cardano.Api.Pretty (renderTx)
import Hydra.Chain.ChainState (ChainSlot (ChainSlot))
import Hydra.Contract.Dummy (dummyValidatorScript, dummyValidatorScriptAlwaysFails)
import Hydra.Contract.HeadTokens qualified as HeadTokens
import Hydra.JSONSchema (prop_validateJSONSchema)
import Hydra.Ledger (ValidationError (..), applyTransactions)
import Hydra.Ledger.Cardano (adjustUTxO, cardanoLedger, mkSimpleTx)
import Hydra.Ledger.Cardano.Builder qualified as Builder
import Hydra.Tx.IsTx (IsTx (..))
import Hydra.Tx.Recover (recoverTx)
import Hydra.Tx.Utils (toHeadOutput)
import Ouroboros.Consensus.Block (GenesisWindow (..))
import Ouroboros.Consensus.Cardano.Block (CardanoEras)
import Ouroboros.Consensus.HardFork.History (
  Bound (..),
  EraEnd (..),
  EraParams (..),
  EraSummary (..),
  SafeZone (..),
  Summary (Summary),
  initBound,
  pattern NoPerasEnabled,
 )
import Ouroboros.Consensus.HardFork.History qualified as Consensus
import Test.Aeson.GenericSpecs (roundtripAndGoldenSpecs)
import Test.Cardano.Ledger.Babbage.Arbitrary ()
import Test.Gen.Cardano.Api.Typed (genChainPoint)
import Test.Hydra.Ledger.Cardano (genFixedSizeSequenceOfSimplePaymentTransactions, genSequenceOfSimplePaymentTransactions)
import Test.Hydra.Node.Fixture (defaultGlobals, defaultLedgerEnv, defaultPParams, testNetworkId)
import Test.Hydra.Tx.Gen (genKeyPair, genOneUTxOFor, genOutputFor, genTxOut, genUTxOAdaOnlyOfSize, genUTxOFor, genValue)
import Test.QuickCheck (
  Property,
  checkCoverage,
  choose,
  conjoin,
  counterexample,
  cover,
  forAll,
  forAllBlind,
  generate,
  ioProperty,
  listOf1,
  property,
  withMaxSuccess,
  (===),
 )
import Test.QuickCheck.Hedgehog (hedgehog)
import Test.Util (propCollisionResistant, utxoNoThunks)

spec :: Spec
spec =
  parallel $ do
    roundtripAndGoldenSpecs (Proxy @AssetName)

    describe "Experimental transactions" $ do
      prop "signing preserves the body and existing witnesses" $
        forAll genKeyPair $ \(_, signingKey) ->
          forAllBlind (arbitrary @Tx) $ \tx ->
            let signed = signTx signingKey tx
                body = Legacy.getTxBody tx
                expected = Legacy.makeSignedTransaction (Legacy.makeShelleyKeyWitness shelleyBasedEra body (WitnessPaymentKey signingKey) : getTxWitnesses tx) body
             in serialiseToCBOR signed === serialiseToCBOR expected

      prop "unsigned view reconstruction preserves the legacy transaction encoding" $
        forAllBlind (arbitrary @Tx) $ \tx ->
          let witnesses = getTxWitnesses tx
              reconstructed = makeSignedTransaction witnesses (getTxBody tx)
              expected = Legacy.makeSignedTransaction witnesses (Legacy.getTxBody tx)
           in serialiseToCBOR reconstructed === serialiseToCBOR expected

      prop "partial construction preserves the legacy transaction encoding" $
        forAll (arbitrary @TxIn) $ \seed ->
          forAll genNonCanonicalHashableScriptData $ \datum ->
            let (vk, _) = genKeyPair `generateWith` 42
                TxIn ident (TxIx ix) = seed
                scriptInput = TxIn ident (TxIx (ix + 1))
                reference = TxIn ident (TxIx (ix + 2))
                script = HeadTokens.mkHeadTokenScript seed
                policy = PolicyId $ hashScript $ PlutusScript script
                assets = PolicyAssets $ Map.singleton (either (error . show) id $ deserialiseFromRawBytes AsAssetName "migration") 1
                spendingWitness = mkScriptReference reference script InlineScriptDatum (toScriptData ())
                inputs = [withWitness seed, (scriptInput, BuildTxWith $ ScriptWitness ScriptWitnessForSpending spendingWitness)]
                output :: TxOutDatum CtxTx -> TxOut CtxTx
                output dat = TxOut (mkVkAddress testNetworkId vk) (lovelaceToValue 2_000_000) dat ReferenceScriptNone
                outputs = [output (TxOutDatumInline datum), output (TxOutSupplementalDatum datum)]
                modern =
                  Builder.buildPartialTransaction $
                    Exp.defaultTxBodyContent
                      & Builder.addInputs [withWitness seed, (scriptInput, Builder.spendingWitness (PReferenceScript reference) (toScriptData ()))]
                      & Builder.addOutputs outputs
                      & Builder.mintAssets script () assets
                      & Exp.setTxInsReference (Exp.TxInsReference [reference] Set.empty)
                      & Exp.setTxValidityLowerBound 10
                      & Exp.setTxValidityUpperBound 20
                      & Exp.setTxExtraKeyWits (Exp.TxExtraKeyWitnesses [verificationKeyHash vk])
                legacy =
                  either (error . show) (Legacy.makeSignedTransaction []) $
                    Legacy.createTransactionBody shelleyBasedEra $
                      Legacy.defaultTxBodyContent shelleyBasedEra
                        & addTxIns inputs
                        & addTxOuts outputs
                        & addTxMintValue (Map.singleton policy (assets, BuildTxWith $ mkScriptWitness script NoScriptDatumForMint (toScriptData ())))
                        & addTxInsReference [reference] mempty
                        & setTxValidityLowerBound (TxValidityLowerBound 10)
                        & setTxValidityUpperBound (TxValidityUpperBound 20)
                        & addTxExtraKeyWits [verificationKeyHash vk]
             in serialiseToCBOR modern === serialiseToCBOR legacy

      prop "Dijkstra payouts preserve Conway inline data and reference scripts" $
        forAll genNonCanonicalHashableScriptData $ \datum ->
          let (vk, _) = genKeyPair `generateWith` 42
              script = HeadTokens.mkHeadTokenScript (arbitrary `generateWith` 42)
              value = lovelaceToValue 5_000_000
              output = TxOut (mkVkAddress testNetworkId vk) value (TxOutDatumInline datum) (mkScriptRef script)
              expected =
                Legacy.TxOut
                  (mkVkAddress testNetworkId vk)
                  (mkTxOutValue value)
                  (Legacy.TxOutDatumInline babbageBasedEra datum)
                  (Legacy.ReferenceScript babbageBasedEra $ toScriptInAnyLang $ PlutusScript script)
              payout = Builder.fromHeadOutput @DijkstraEra output
           in conjoin
                [ payout === expected
                , toHeadOutput (toCtxUTxOTxOut payout) === Just output
                ]

      prop "Dijkstra recovery returns the assets of a Conway deposit" $
        forAll (arbitrary @TxIn) $ \input@(TxIn txId' _) ->
          let (vk, _) = genKeyPair `generateWith` 42
              asset = AssetId (HeadTokens.headPolicyId input) (unsafeAssetName "asset")
              value = lovelaceToValue 5_000_000 <> fromList [(asset, 1)]
              output = TxOut (mkVkAddress testNetworkId vk) value TxOutDatumNone ReferenceScriptNone
              recovered = recoverTx @DijkstraEra txId' (UTxO.singleton input output) 10
              expected = Legacy.TxOut (mkVkAddress testNetworkId vk) (mkTxOutValue value) Legacy.TxOutDatumNone Legacy.ReferenceScriptNone
           in txOuts' recovered === [expected]

      prop "zero-fee construction preserves outputs, metadata and legacy encoding" $
        forAll (arbitrary @TxIn) $ \seed ->
          forAll genNonCanonicalHashableScriptData $ \datum ->
            let (vk, sk) = genKeyPair `generateWith` 42
                outputs = [TxOut (mkVkAddress testNetworkId vk) (lovelaceToValue 2_000_000) (TxOutSupplementalDatum datum) ReferenceScriptNone]
                metadata = TxMetadata $ Map.singleton 14 $ TxMetaList $ TxMetaNumber <$> [1, 2, 3, 4, 5]
                modern =
                  Builder.makeTransaction outputs $
                    Exp.defaultTxBodyContent
                      & Builder.addKeyInputs [seed]
                      & Exp.setTxFee 0
                      & Exp.setTxMetadata metadata
                legacy =
                  either (error . show) (\body -> Legacy.signShelleyTransaction shelleyBasedEra body [WitnessPaymentKey sk]) $
                    Legacy.createTransactionBody shelleyBasedEra $
                      Legacy.defaultTxBodyContent shelleyBasedEra
                        & addTxIns [withWitness seed]
                        & addTxOuts outputs
                        & setTxFee (TxFeeExplicit 0)
                        & setTxMetadata (TxMetadataInEra metadata)
             in case modern of
                  Left err -> counterexample (show err) False
                  Right tx ->
                    let signed = signTx sk tx
                     in conjoin
                          [ Legacy.getTxBody signed === Legacy.getTxBody legacy
                          , getTxId (getTxBody signed) === Legacy.getTxId (Legacy.getTxBody legacy)
                          , getTxWitnesses signed === getTxWitnesses legacy
                          , serialiseToCBOR signed === serialiseToCBOR legacy
                          ]

      prop "output inspection preserves inline and supplemental datum bytes" $
        forAll genNonCanonicalHashableScriptData $ \datum ->
          let (vk, _) = genKeyPair `generateWith` 42
              output :: TxOutDatum CtxTx -> TxOut CtxTx
              output dat = TxOut (mkVkAddress testNetworkId vk) (lovelaceToValue 2_000_000) dat ReferenceScriptNone
              outputs = [output (TxOutDatumInline datum), output (TxOutSupplementalDatum datum)]
              ledgerDatum = toLedgerData datum
              content =
                Exp.defaultTxBodyContent
                  & Exp.setTxOuts (Exp.TxOut . toLedgerTxOut . toCtxUTxOTxOut <$> outputs)
                  & Exp.setTxSupplementalDatums (Map.singleton (Ledger.hashData ledgerDatum) ledgerDatum)
                  & Exp.setTxProtocolParams (Ledger.emptyPParams @LedgerEra)
           in case Exp.makeUnsignedTx Exp.ConwayEra content of
                Left err -> counterexample (show err) False
                Right (Exp.UnsignedTx ledgerTx) ->
                  let inspected = txOuts' (fromLedgerTx ledgerTx)
                   in conjoin
                        [ inspected === outputs
                        , (getOriginalScriptDataBytes <$> mapMaybe txOutScriptData inspected)
                            === replicate 2 (getOriginalScriptDataBytes datum)
                        ]

    describe "EpochInfo" $ do
      it "fixedEpochInfo gives wrong slot-to-time for multi-era chains" $ do
        -- On a real chain (mainnet/testnet), Byron era has 20s slots and
        -- Shelley+ has 1s slots. fixedEpochInfo uses a single slot length,
        -- which produces wrong POSIXTime conversions for Plutus scripts.
        let
          -- Byron era: 21600 slots per epoch, 20s per slot, runs for 208 epochs
          byronSlots = 21600 * 208 -- 4,492,800 slots
          byronSecondsPerSlot = 20
          byronDuration = byronSlots * byronSecondsPerSlot -- seconds
          -- A slot well into the Shelley era (1s slots)
          testSlot = SlotNo (byronSlots + 1000)
          -- Expected time: byron duration + 1000 seconds (1s per Shelley slot)
          expectedRelativeTime = byronDuration + 1000

          -- What fixedEpochInfo computes (assumes 1s slots from genesis):
          fixedRelativeTime = unSlotNo testSlot -- 4,493,800 seconds

        -- The actual time via era-aware interpreter
        let eraHistory = multiEraHistory
            EraHistory interpreter = eraHistory
        case Consensus.interpretQuery interpreter (Consensus.slotToWallclock testSlot) of
          Left err -> expectationFailure $ "Failed to query era history: " <> show err
          Right (relTime, _slotLen) -> do
            -- Era-aware gives the correct time (byron duration + 1000s)
            relTime `shouldBe` RelativeTime (fromIntegral expectedRelativeTime)
            -- This differs from what fixedEpochInfo would compute
            relTime `shouldNotBe` RelativeTime (fromIntegral fixedRelativeTime)

      it "fixedEpochInfo causes wrong Globals for L2 Plutus evaluation on mainnet" $ do
        -- This test demonstrates the actual bug: Globals constructed with
        -- fixedEpochInfo (as in newGlobals) will have a different epochInfo
        -- than Globals constructed with the correct era-aware EpochInfo.
        -- When Ledger.applyTx evaluates Plutus scripts, it uses
        -- Globals.epochInfo to convert slot numbers to POSIXTime in the
        -- ScriptContext. With the wrong epochInfo, time-sensitive Plutus
        -- scripts receive incorrect time values.
        let shelleySlotLength = mkSlotLength 1
            shelleyEpochSize = EpochSize 432000
            -- Fixed epoch info
            fixedEI :: EpochInfo (Either Text)
            fixedEI = fixedEpochInfo shelleyEpochSize shelleySlotLength
            -- Correct for multi-era
            EraHistory interpreter = multiEraHistory
            eraAwareEI :: EpochInfo (Either Text)
            eraAwareEI =
              hoistEpochInfo (first show . runExcept) $
                Consensus.interpreterToEpochInfo interpreter
            -- A slot in the Shelley era
            testSlot = SlotNo 5000000

        -- fixedEpochInfo says: slot 5000000 * 1s = 5000000s from system start
        -- Era-aware says: byron(4492800 slots * 20s) + shelley(507200 slots * 1s)
        --               = 89856000 + 507200 = 90363200s
        epochInfoSlotToRelativeTime fixedEI testSlot `shouldBe` Right (RelativeTime 5000000)
        epochInfoSlotToRelativeTime eraAwareEI testSlot `shouldBe` Right (RelativeTime 90363200)

    -- XXX: Move API conformance tests to API specs and add any missing ones
    describe "UTxO" $ do
      prop "JSON encoding of UTxO according to schema" $
        prop_validateJSONSchema @UTxO "api.json" $
          key "components" . key "schemas" . key "UTxO"

      -- TODO(SN): rather ensure we use bech32 for addresses as a test
      it "parses a specific UTxO" $ do
        let bs =
              "{\"9fdc525c20bc00d9dfa9d14904b65e01910c0dfe3bb39865523c1e20eaeb0903#0\":\
              \  {\"address\":\"addr1vx35vu6aqmdw6uuc34gkpdymrpsd3lsuh6ffq6d9vja0s6spkenss\",\
              \   \"value\":{\"lovelace\":14}}}"
        shouldParseJSONAs @UTxO bs

      prop "round-trips TxOut with non-canonical inline datum via cardano-api FromJSON" $
        forAll genNonCanonicalHashableScriptData $ \hsd ->
          let (vk, _) = genKeyPair `generateWith` 42
              addr = mkVkAddress testNetworkId vk
              txOut =
                TxOut
                  addr
                  (lovelaceToValue 2_000_000)
                  (TxOutDatumInline hsd)
                  ReferenceScriptNone ::
                  TxOut CtxUTxO
           in case Aeson.eitherDecode @(TxOut CtxUTxO) (Aeson.encode txOut) of
                Left err -> counterexample err False
                Right _ -> property True

      prop "JSON decoding preserves hash for non-canonical inline datum" $
        forAll genNonCanonicalHashableScriptData $ \hsd ->
          let (vk, _) = genKeyPair `generateWith` 42
              addr = mkVkAddress testNetworkId vk
              txOut =
                TxOut
                  addr
                  (lovelaceToValue 2_000_000)
                  (TxOutDatumInline hsd)
                  ReferenceScriptNone ::
                  TxOut CtxUTxO
           in case parseEither (parseJSON @(TxOut CtxUTxO)) (Aeson.toJSON txOut) of
                Left err -> counterexample err False
                Right (TxOut _ _ (TxOutDatumInline hsd') _) ->
                  hashScriptDataBytes hsd === hashScriptDataBytes hsd'
                Right _ ->
                  counterexample "Expected TxOutDatumInline after round-trip" False

    describe "PParams" $
      prop "Roundtrip JSON encoding" roundtripPParams

    describe "UTxO strictness" $ do
      prop "applyTransactions yields a thunk-free UTxO" prop_applyTransactionsThunkFree
      prop "utxoFromTx yields a thunk-free UTxO" prop_utxoFromTxThunkFree
      prop "applyTxTo yields a thunk-free UTxO" prop_applyTxToThunkFree
      prop "adjustUTxO yields a thunk-free UTxO" prop_adjustUTxOThunkFree
      prop "JSON decoding yields a thunk-free UTxO" prop_jsonDecodeThunkFree
      prop "CBOR decoding yields a thunk-free UTxO" prop_cborDecodeThunkFree

    describe "TxIn" $
      it "rejects a JSON output index that would wrap to zero" $ do
        ident <- generate arbitrary
        let parseIndex ix = parseEither (parseJSON @TxIn) $ Aeson.String $ serialiseToRawBytesHexText ident <> "#" <> ix
        parseIndex "65535" `shouldBe` Right (TxIn ident (TxIx 65535))
        parseIndex "65536" `shouldSatisfy` isLeft

    describe "Tx" $ do
      prop "JSON encoding of Tx according to schema" $
        prop_validateJSONSchema @Tx "api.json" $
          key "components" . key "schemas" . key "Transaction"

    describe "applyTransactions" $ do
      it "rejects an otherwise valid payment to an unsupported Byron output" $ do
        (vk, sk) <- generate genKeyPair
        input <- generate arbitrary
        byronKey <- Legacy.generateSigningKey Byron.AsByronKey
        let byron = Legacy.makeByronAddress testNetworkId (Legacy.getVerificationKey byronKey)
            value = lovelaceToValue 20_000_000
            output = TxOut (mkVkAddress testNetworkId vk) value TxOutDatumNone ReferenceScriptNone
            utxo = UTxO.singleton input output
        tx <- either (fail . show) pure $ mkSimpleTx (input, output) (ByronAddressInEra byron, value) (mkSecret sk)
        first snd (applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) utxo [tx])
          `shouldBe` Left (ValidationError "transaction creates an output that cannot be represented on chain")
      prop "works with valid transaction" appliesValidTransaction
      prop "works with valid transaction deserialised from JSON" appliesValidTransactionFromJSON
      prop "matches full ledger validation for a sequence of payments" applyTransactionsEquivalence
      it "preserves reference inputs and unspent collateral" $
        checkScriptPayment Ledger.Phase2Valid dummyValidatorScript
      it "spends only collateral and creates its return on phase-2 failure" $
        checkScriptPayment Ledger.Phase2Invalid dummyValidatorScriptAlwaysFails
      prop "rejects a transaction stripped of its key witness" rejectsUnwitnessedTransaction
      prop "rejects a transaction producing an output under a name already in the set" rejectsReusedOutputName

    describe "Generators" $ do
      propCollisionResistant "arbitrary @TxIn" (arbitrary @TxIn)
      propCollisionResistant "arbitrary @TxId" (arbitrary @TxId)
      propCollisionResistant "arbitrary @(VerificationKey PaymentKey)" (arbitrary @(VerificationKey PaymentKey))
      propCollisionResistant "arbitrary @(Hash PaymentKey)" (arbitrary @(Hash PaymentKey))
      propCollisionResistant "genUTxOFor" (genUTxOFor (arbitrary `generateWith` 42))
      propCollisionResistant "genOneUTxOFor" (genOneUTxOFor (arbitrary `generateWith` 42))

      describe "genTxOut" $
        it "does generate good values" $
          forAll genTxOut propGeneratesGoodTxOut

      describe "genOutputFor" $
        it "has enough lovelace to cover assets" $
          forAll (arbitrary >>= genOutputFor) propHasEnoughLovelace

      describe "genValue" $
        it "produces realistic values" $
          forAll genValue propRealisticValue

      describe "genChainPoint" $
        prop "generates only some genesis points" $
          checkCoverage $
            forAll (hedgehog genChainPoint) $ \cp ->
              cover 80 (cp /= ChainPointAtGenesis) "not at genesis" $ property True

shouldParseJSONAs :: forall a. (HasCallStack, FromJSON a) => LByteString -> Expectation
shouldParseJSONAs bs =
  case Aeson.eitherDecode bs of
    Left err -> failure err
    Right (_ :: a) -> pure ()

-- | Test that the 'PParams' To/FromJSON instances to roundtrip.
roundtripPParams :: PParams LedgerEra -> Property
roundtripPParams pparams = do
  case Aeson.decode (Aeson.encode pparams) of
    Nothing ->
      property False
    Just actual ->
      pparams === actual

applyTransactionsEquivalence :: Property
applyTransactionsEquivalence =
  forAllBlind genSequenceOfSimplePaymentTransactions $ \(inputs, txs) ->
    forAllBlind (genUTxOAdaOnlyOfSize 5) $ \unrelated ->
      let utxo = inputs <> unrelated
          actual = applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) utxo txs
       in conjoin
            [ actual === foldM applyWithFullUTxO utxo txs
            , actual === Right (foldl' (flip applyTxTo) utxo txs)
            ]

-- | Run cardano-ledger on the entire set and use its resulting state directly.
-- These fixtures have no withdrawals or Hydra-specific output errors.
applyWithFullUTxO :: UTxO -> Tx -> Either (Tx, ValidationError) UTxO
applyWithFullUTxO utxo tx =
  case Ledger.applyTxWithFullValidation defaultGlobals defaultLedgerEnv fullState (UnsafeMkMempoolTx $ toLedgerTx tx) of
    Left (ConwayApplyTxError (err :| _)) -> Left (tx, ValidationError $ show err)
    Right (Ledger.LedgerState{Ledger.lsUTxOState = us}, _) ->
      Right . forceNewEntries utxo . UTxO.fromShelleyUTxO shelleyBasedEra $ Ledger.utxosUtxo us
 where
  fullState = def & Ledger.lsUTxOStateL . Ledger.utxoL .~ UTxO.toShelleyUTxO shelleyBasedEra utxo

checkScriptPayment :: Ledger.IsPhase2Valid -> PlutusScript -> Expectation
checkScriptPayment validity script = do
  (vk, sk) <- generate genKeyPair
  ident <- generate arbitrary
  let spending = TxIn ident (TxIx 0)
      reference = TxIn ident (TxIx 1)
      collateral = TxIn ident (TxIx 2)
      unrelated = TxIn ident (TxIx 3)
      value = lovelaceToValue 20_000_000
      address = mkVkAddress testNetworkId vk
      output = TxOut address value TxOutDatumNone ReferenceScriptNone
      -- Allow for the reference script fee and return the remaining collateral.
      change = TxOut address (lovelaceToValue 18_000_000) TxOutDatumNone ReferenceScriptNone
      scriptOut = TxOut (mkScriptAddress testNetworkId script) value (TxOutDatumInline (toScriptData ())) ReferenceScriptNone
      refOut = TxOut address value TxOutDatumNone (mkScriptRef script)
      utxo = forceUTxO $ UTxO.fromList [(spending, scriptOut), (reference, refOut), (collateral, output), (unrelated, output)]
      witness = mkScriptReference reference script InlineScriptDatum (toScriptData ())
      partial =
        toLedgerTx . Builder.buildPartialTransaction $
          Exp.defaultTxBodyContent
            & Builder.addInputs [(spending, BuildTxWith $ ScriptWitness ScriptWitnessForSpending witness)]
            & Builder.addOutputs [TxOut address (lovelaceToValue 19_000_000) TxOutDatumNone ReferenceScriptNone]
            & Exp.setTxFee 1_000_000
            & Exp.setTxInsReference (Exp.TxInsReference [reference] Set.empty)
            & Exp.setTxInsCollateral [collateral]
      -- The partial builder leaves execution budgets empty.
      Redeemers rs = partial ^. Ledger.witsTxL . Ledger.rdmrsTxWitsL
      budgeted = partial & Ledger.witsTxL . Ledger.rdmrsTxWitsL .~ Redeemers (fmap (\(d, _) -> (d, Plutus.ExUnits 2_000_000 500_000_000)) rs)
      integrity = hashScriptIntegrity <$> mkScriptIntegrity defaultPParams budgeted (Set.singleton Plutus.PlutusV3)
      tx =
        signTx sk . fromLedgerTx $
          budgeted
            & Ledger.bodyTxL . Ledger.scriptIntegrityHashTxBodyL .~ integrity
            & Ledger.bodyTxL . Ledger.collateralReturnTxBodyL .~ pure (toLedgerTxOut change)
            & Ledger.bodyTxL . Ledger.totalCollateralTxBodyL .~ pure (Coin 2_000_000)
            & Ledger.isPhase2ValidTxL .~ validity
      apply u = applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) u [tx]
  -- Inspect the result before equality can force any of its contents.
  actual <- either (fail . show . snd) pure $ apply utxo
  utxoNoThunks actual >>= (`shouldSatisfy` isNothing)
  Right actual `shouldBe` applyWithFullUTxO utxo tx
  forM_ [spending, reference, collateral] $ \missing -> do
    let incomplete = UTxO $ Map.delete missing (UTxO.unUTxO utxo)
    apply incomplete `shouldSatisfy` isLeft
    apply incomplete `shouldBe` applyWithFullUTxO incomplete tx

-- | On layer 1 an output's name derives from the transaction producing it, so
-- it can never be in the set already. In a head it can: a deposit names its
-- outputs in its datum, and a depositor can pick the name an upcoming
-- transaction will produce. cardano-ledger accepts such a transaction, and the
-- 'TxIn'-keyed bookkeeping would then keep one of the two outputs and drop the
-- other. The ledger must reject it instead.
rejectsReusedOutputName :: Property
rejectsReusedOutputName =
  forAllBlind (genFixedSizeSequenceOfSimplePaymentTransactions 1) $ \(utxo, txs) ->
    forAllBlind genTxOut $ \occupant ->
      conjoin
        [ -- An entry already sitting under the name of the first output of 'tx'.
        let occupied = utxo <> UTxO.singleton (TxIn (getTxId (getTxBody tx)) (TxIx 0)) occupant
         in case applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) occupied [tx] of
              Left (rejected, _) -> rejected === tx
              Right _ ->
                property False
                  & counterexample "accepted a transaction re-using an output name"
        | tx <- txs
        ]

-- | A transaction submitted to a head without its signature is rejected by the
-- ledger, and the reason names the missing witness. The node passes that reason
-- through verbatim in the @TxInvalid@ output, so clients match on this string.
rejectsUnwitnessedTransaction :: Property
rejectsUnwitnessedTransaction =
  forAllBlind (genFixedSizeSequenceOfSimplePaymentTransactions 1) $ \(utxo, txs) ->
    let unwitnessed = [makeSignedTransaction [] (getTxBody tx) | tx <- txs]
     in case applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) utxo unwitnessed of
          Left (_, ValidationError{reason}) ->
            property ("MissingVKeyWitnessesUTXOW" `isInfixOf` reason)
              & counterexample ("rejected for another reason: " <> unpack reason)
          Right _ ->
            property False
              & counterexample "an unwitnessed transaction was accepted"

appliesValidTransaction :: Property
appliesValidTransaction =
  forAllBlind genSequenceOfSimplePaymentTransactions $ \(utxo, txs) ->
    let result = applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) utxo txs
     in case result of
          Right _ -> property True
          Left (tx, err) ->
            property False
              & counterexample ("Error: " <> show err)
              & counterexample ("Failing tx: " <> renderTx tx)
              & counterexample ("All txs: " <> unpack (decodeUtf8With lenientDecode $ prettyPrintJSON txs))
              & counterexample ("Initial UTxO: " <> unpack (decodeUtf8With lenientDecode $ prettyPrintJSON utxo))

appliesValidTransactionFromJSON :: Property
appliesValidTransactionFromJSON =
  forAllBlind genSequenceOfSimplePaymentTransactions $ \(utxo, txs) ->
    let encoded = encode txs
        result = eitherDecode encoded >>= first show . applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) utxo
     in isRight result
          & counterexample ("Result: " <> show result)
          & counterexample ("All txs: " <> unpack (decodeUtf8With lenientDecode $ prettyPrintJSON txs))
          & counterexample ("Initial UTxO: " <> unpack (decodeUtf8With lenientDecode $ prettyPrintJSON utxo))

-- | A transaction or transaction output can usually only contain a realistic
-- number of native asset entries. This property checks a realistic order of
-- magnitude (100).
propRealisticValue :: Value -> Property
propRealisticValue value =
  numberOfAssets < 100
    & counterexample ("too many individual assets: " <> show numberOfAssets)
 where
  numberOfAssets = length (toList value)

-- | Check that an output has enough lovelace to cover asset deposits.
propHasEnoughLovelace :: TxOut CtxUTxO -> Property
propHasEnoughLovelace txOut =
  ensureMinCoinTxOut defaultPParams (toLedgerTxOut txOut) === toLedgerTxOut txOut
    & counterexample "ensureMinCoinTxOut deemed not enough lovelace in txOut"

-- | Check that the given 'TxOut' fulfills several requirements and does not use
-- unsupported features. See 'genTxOut' for rationale.
propGeneratesGoodTxOut :: TxOut CtxUTxO -> Property
propGeneratesGoodTxOut txOut =
  checkCoverage $
    conjoin
      [ propNoReferenceScript
      , propNoByronAddress
      , propRealisticValue (txOutValue txOut)
      , propHasEnoughLovelace txOut
      ]
      & cover 5 hasDatum "has datum"
      & cover 5 isVKOutput "is VK output"
      & cover 5 isScriptOutput "is Script output"
      & cover 1 hasOnlyADA "has only ADA"
      & cover 1 hasMultiAssets "has multiple assets "
 where
  propNoReferenceScript =
    txOutReferenceScript txOut
      === ReferenceScriptNone
      & counterexample "generated reference script"

  propNoByronAddress = case txOutAddress txOut of
    ByronAddressInEra ByronAddress{} -> property False & counterexample "generated byron address"
    ShelleyAddressInEra ShelleyAddress{} -> property True

  hasDatum = txOutDatum txOut /= TxOutDatumNone

  hasOnlyADA = all (\(an, _) -> an == AdaAssetId) assets

  hasMultiAssets = any (\(an, _) -> an /= AdaAssetId) assets

  assets = toList $ txOutValue txOut

  isVKOutput = case txOutAddress txOut of
    ByronAddressInEra ByronAddress{} -> False
    ShelleyAddressInEra (ShelleyAddress _ cred _) ->
      case cred of
        KeyHashObj{} -> True
        ScriptHashObj{} -> False

  isScriptOutput = case txOutAddress txOut of
    ByronAddressInEra ByronAddress{} -> False
    ShelleyAddressInEra (ShelleyAddress _ cred _) ->
      case cred of
        KeyHashObj{} -> False
        ScriptHashObj{} -> True

-- UTXO strictness properties

-- the workhorse: deep heap inspection, no instances needed
utxoIsThunkFree :: UTxO -> Property
utxoIsThunkFree utxo = ioProperty $ do
  mThunk <- utxoNoThunks utxo
  pure $
    isNothing mThunk
      & counterexample ("Thunk found: " <> show mThunk)

prop_applyTransactionsThunkFree :: Property
prop_applyTransactionsThunkFree =
  forAllBlind genSequenceOfSimplePaymentTransactions $ \(utxo, txs) ->
    -- Force the input first: with an empty transaction list the input is
    -- returned unchanged, so the guarantee is compositional, like for
    -- adjustUTxO.
    case applyTransactions (cardanoLedger defaultGlobals defaultLedgerEnv) (ChainSlot 0) (forceUTxO utxo) txs of
      Left (_tx, err) -> property False & counterexample ("tx did not apply: " <> show err)
      Right utxo' -> utxoIsThunkFree utxo'

-- NOTE: The following three properties use raw ledger-generated transactions
-- (covering datums, multi-assets and reference scripts) which are large, so
-- the number of cases is capped to keep the suite fast.

prop_utxoFromTxThunkFree :: Property
prop_utxoFromTxThunkFree =
  withMaxSuccess 20 $
    forAllBlind (arbitrary @Tx) $ \tx ->
      utxoIsThunkFree (utxoFromTx tx)

prop_adjustUTxOThunkFree :: Property
prop_adjustUTxOThunkFree =
  withMaxSuccess 20 $
    forAllBlind arbitrary $ \(tx, utxo) ->
      -- Force the input first: adjustUTxO only guarantees a thunk-free
      -- result for a thunk-free input, since carried-over entries are
      -- moved by reference, not rebuilt.
      utxoIsThunkFree (adjustUTxO tx (forceUTxO utxo))

prop_applyTxToThunkFree :: Property
prop_applyTxToThunkFree =
  withMaxSuccess 20 $
    forAllBlind arbitrary $ \(tx, utxo) ->
      utxoIsThunkFree (applyTxTo @Tx tx (forceUTxO utxo))

-- NOTE: Deserialization is an ingress point for UTxO into the head logic
-- (persisted state, network messages, client API), so decoding must yield
-- thunk-free values without relying on the input having been forced.

prop_jsonDecodeThunkFree :: Property
prop_jsonDecodeThunkFree =
  withMaxSuccess 20 $
    forAllBlind (arbitrary @UTxO) $ \utxo ->
      case Aeson.eitherDecode (Aeson.encode utxo) of
        Left err -> property False & counterexample ("decoding failed: " <> err)
        Right utxo' -> utxoIsThunkFree utxo'

prop_cborDecodeThunkFree :: Property
prop_cborDecodeThunkFree =
  withMaxSuccess 20 $
    forAllBlind (arbitrary @UTxO) $ \utxo ->
      case decodeFull' (serialize' utxo) of
        Left err -> property False & counterexample ("decoding failed: " <> show err)
        Right utxo' -> utxoIsThunkFree utxo'

-- | A realistic multi-era 'EraHistory' mimicking mainnet/testnet where:
-- - Byron era: 21600 slots/epoch, 20s/slot, runs for 208 epochs (4,492,800 slots)
-- - Shelley+ era: 432000 slots/epoch, 1s/slot, open-ended
--
-- This causes slot-to-time conversions to differ from a simple fixedEpochInfo
-- because Byron slots are 20x longer than Shelley slots.
multiEraHistory :: EraHistory
multiEraHistory =
  EraHistory (mkInterpreter summary)
 where
  byronSlotsPerEpoch = 21600
  byronEpochs = 208
  byronSlots = byronSlotsPerEpoch * byronEpochs -- 4,492,800
  byronSlotLength = mkSlotLength 20
  byronDurationSeconds = fromIntegral byronSlots * 20 -- 89,856,000 seconds
  summary :: Summary (CardanoEras StandardCrypto)
  summary =
    Summary $
      NonEmptyCons
        byronEra
        ( NonEmptyOne shelleyEra
        )

  byronEra =
    EraSummary
      { eraStart = initBound
      , eraEnd =
          EraEnd
            Bound
              { boundTime = RelativeTime byronDurationSeconds
              , boundSlot = SlotNo byronSlots
              , boundEpoch = EpochNo byronEpochs
              , boundNextPerasRound = boundNextPerasRound initBound
              }
      , eraParams =
          EraParams
            { eraEpochSize = EpochSize byronSlotsPerEpoch
            , eraSlotLength = byronSlotLength
            , eraSafeZone = StandardSafeZone (2 * byronSlotsPerEpoch)
            , eraGenesisWin = GenesisWindow (2 * byronSlotsPerEpoch)
            , eraPerasRoundLength = NoPerasEnabled
            }
      }

  shelleyEra =
    EraSummary
      { eraStart =
          Bound
            { boundTime = RelativeTime byronDurationSeconds
            , boundSlot = SlotNo byronSlots
            , boundEpoch = EpochNo byronEpochs
            , boundNextPerasRound = boundNextPerasRound initBound
            }
      , eraEnd = EraUnbounded
      , eraParams =
          EraParams
            { eraEpochSize = EpochSize 432000
            , eraSlotLength = mkSlotLength 1
            , eraSafeZone = UnsafeIndefiniteSafeZone
            , eraGenesisWin = GenesisWindow 432000
            , eraPerasRoundLength = NoPerasEnabled
            }
      }

-- | Generate 'HashableScriptData' whose CBOR uses a definite-length array for
-- constructor fields instead of the Plutus-canonical indefinite-length form.
-- Both encodings are valid on L1, but cardano-api's 'FromJSON' re-canonicalises,
-- producing a different hash — the root cause of the replay crash-loop.
genNonCanonicalHashableScriptData :: Gen HashableScriptData
genNonCanonicalHashableScriptData = do
  constrIdx <- choose (0, 6 :: Int)
  args <- listOf1 $ choose (0, 23 :: Int)
  let tagBytes = [0xd8, 0x79 + fromIntegral constrIdx] :: [Word8]
      arrayHdr = [0x80 + fromIntegral (length args)] :: [Word8]
      argBytes = map fromIntegral args :: [Word8]
      bytes = BS.pack (tagBytes <> arrayHdr <> argBytes)
  case deserialiseFromCBOR AsHashableScriptData bytes of
    Left _ -> genNonCanonicalHashableScriptData
    Right hsd -> pure hsd
