{-# LANGUAGE DuplicateRecordFields #-}

-- XXX: Move this one level up to avoid weird naming?
module Hydra.Tx.Contract.ContractSpec where

import Hydra.Prelude hiding (label)
import Test.Hydra.Prelude

import Cardano.Api qualified as Cardano
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Crypto.Util (SignableRepresentation (getSignableRepresentation))
import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.Babbage.TxInfo (transTxOutV2)
import Cardano.Ledger.BaseTypes qualified as Ledger
import Cardano.Ledger.Plutus.TxInfo (TxOutSource (TxOutFromOutput))
import Control.Lens ((%~), (.~), (^.))
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.List qualified as List
import Data.Maybe (fromJust)
import Hydra.Cardano.Api (
  AssetId (..),
  CtxTx,
  CtxUTxO,
  Tx,
  TxOut,
  TxOutDatum,
  UTxO,
  filterValue,
  fromCtxUTxOTxOut,
  minUTxOValue,
  mkTxOutDatumInline,
  modifyTxOutDatum,
  modifyTxOutValue,
  resolveInputsUTxO,
  selectLovelace,
  serialiseToRawBytesHexText,
  toLedgerTxOut,
  toPlutusCurrencySymbol,
  toPlutusTxOut,
  toScriptData,
  toShelleyNetwork,
  txOutValue,
  txOuts',
 )
import Hydra.Cardano.Api qualified as Api
import Hydra.Cardano.Api.Pretty (renderTxWithUTxO)
import Hydra.Contract.Commit qualified as Commit
import Hydra.Contract.Deposit (DepositRedeemer (..))
import Hydra.Contract.Error (toErrorCode)
import Hydra.Contract.Head (verifySnapshotSignature)
import Hydra.Contract.HeadError (HeadError (FanoutUTxOHashMismatch, FinalPartialFanoutMembershipFailed, PartialFanoutMembershipFailed, SignatureVerificationFailed))
import Hydra.Contract.HeadState qualified as Head
import Hydra.Contract.HeadTokens (mkHeadTokenScript)
import Hydra.Contract.Util qualified as OnChain
import Hydra.Plutus.Orphans ()
import Hydra.Tx (
  Snapshot (..),
  commitOutputsHash,
  deriveParty,
  hashUTxO,
  headIdToCurrencySymbol,
  partyToChain,
 )
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.ContestationPeriod (toChain)
import Hydra.Tx.Contract.Close.CloseAny (genCloseAnyMutation, healthyCloseAnyTx)
import Hydra.Tx.Contract.Close.CloseCommitUnused (genCloseCommitUnusedMutation, healthyCloseCommitPendingTx)
import Hydra.Tx.Contract.Close.CloseCommitUsed (genCloseCommitUsedMutation, healthyCloseCommitAppliedTx)
import Hydra.Tx.Contract.Close.CloseInitial (genCloseInitialMutation, healthyCloseInitialAfterIncrementTx, healthyCloseInitialTx)
import Hydra.Tx.Contract.Close.CloseUnused (genCloseCurrentMutation, healthyCloseCurrentTx)
import Hydra.Tx.Contract.Close.CloseUsed (genCloseOutdatedMutation, healthyCloseOutdatedNoPendingTx, healthyCloseOutdatedTx)
import Hydra.Tx.Contract.Contest.ContestCurrent (genContestMutation)
import Hydra.Tx.Contract.Contest.ContestDec (genContestDecMutation, genContestUsedMutation, healthyContestUsedTx)
import Hydra.Tx.Contract.Contest.ContestInc (genContestIncMutation, healthyContestIncTx)
import Hydra.Tx.Contract.Contest.Healthy (healthyContestTx)
import Hydra.Tx.Contract.Decrement (decrementWithIncompleteSignatures, genDecrementMutation, healthyDecrementTx, healthySnapshot)
import Hydra.Tx.Contract.Deposit (genDepositMutation, genHealthyDepositTx, healthyDeadline)
import Hydra.Tx.Contract.FanOut (fanoutTxWithOverlappingSets, genFanoutMutation, healthyFanoutTx, healthyFanoutTxWithWalletChange)
import Hydra.Tx.Contract.FanOut qualified as FanOut
import Hydra.Tx.Contract.FanoutSnapshotIdentity (FanoutIdentityScenario (..), excludedUTxO, fanoutIdentityScenarios, liveUTxO, substitutedFullUTxO, victimUTxO)
import Hydra.Tx.Contract.FinalPartialFanout (genFinalPartialFanoutMutation, healthyFinalPartialFanoutTx)
import Hydra.Tx.Contract.Increment (genIncrementMutation, healthyDeposited, healthyIncrementTx, incrementWithIncompleteSignatures)
import Hydra.Tx.Contract.Init (genInitMutation, healthyHeadParameters, healthyInitTx, healthyParticipants)
import Hydra.Tx.Contract.PartialFanout (genPartialFanoutMutation, healthyIntermediatePartialFanoutTx, healthyPartialFanoutTx, healthyPartialFanoutTxWithDuplicates, healthyPartialFanoutTxWithUnburnedToken, liveFanoutWithPresettledTx, presettledCloseTx, presettledFanoutAttackFromProgressTx, presettledFanoutAttackTx)
import Hydra.Tx.Contract.PartialFanout qualified as PartialFanout
import Hydra.Tx.Contract.Recover (genRecoverMutation, healthyRecoverTx)
import Hydra.Tx.Crypto (aggregate, sign, toPlutusSignatures)
import Hydra.Tx.Deposit qualified as Deposit
import Hydra.Tx.DepositPeriod qualified as DP
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.Init (mkHeadOutput)
import Hydra.Tx.Observe qualified as Observation
import Hydra.Tx.Utils (headTokensFromValue, hydraHeadV2AssetName, verificationKeyToOnChainId)
import PlutusLedgerApi.V3 (PubKeyHash (..), fromBuiltin, toBuiltin)
import Test.Hydra.Tx.Deposit (mkDepositOutput)
import Test.Hydra.Tx.Fixture (defaultPParams, testHeadId, testNetworkId, testPolicyId, testSeedInput)
import Test.Hydra.Tx.Gen (
  genUTxOSized,
  genUTxOWithSimplifiedAddresses,
  propTransactionEvaluates,
  propTransactionFailsEvaluation,
  shrinkUTxO,
 )
import Test.Hydra.Tx.Mutation (Mutation (..), SomeMutation (..), applyMutation, propMutation, propTransactionFailsPhase2)
import Test.QuickCheck (
  Property,
  checkCoverage,
  counterexample,
  forAll,
  forAllBlind,
  forAllShrink,
  property,
  resize,
  shuffle,
  (=/=),
  (===),
  (==>),
 )
import Test.QuickCheck.Instances ()

-- | Shared by the per-commit (throttled) and nightly (deep) hashing runs.
txOutHashingProps :: Spec
txOutHashingProps = do
  prop "hashUTxO == OnChain.hashTxOuts (on sorted tx outs)" prop_consistentOnAndOffChainHashOfTxOuts
  prop "OnChain.hashPreSerializedCommits == OnChain.hashTxOuts (on sorted tx outs)" prop_consistentHashPreSerializedCommits
  prop "does care about ordering of TxOut" prop_hashingCaresAboutOrderingOfTxOuts

-- Change the fee so an observer using the original Conway ID fails the test.
dijkstraFixture :: (Tx, UTxO) -> IO (Cardano.Tx Cardano.DijkstraEra, Cardano.UTxO Cardano.DijkstraEra)
dijkstraFixture (tx, utxo) = do
  upgraded <- either (failure . show) pure $ Ledger.upgradeTx @Ledger.DijkstraEra (Api.toLedgerTx tx)
  let tx' = Api.fromLedgerTx $ upgraded & Ledger.bodyTxL . Ledger.feeTxBodyL %~ (+ 1)
      upgrade :: TxOut CtxUTxO -> Cardano.TxOut CtxUTxO Cardano.DijkstraEra
      upgrade = Api.fromLedgerTxOut . Ledger.upgradeTxOut . toLedgerTxOut
  pure (tx', UTxO.fromList $ second upgrade <$> UTxO.toList utxo)

spec :: Spec
spec = parallel $ do
  describe "Dijkstra observation" $ do
    forM_
      [ ("Init", healthyInitTx)
      , ("Increment", healthyIncrementTx)
      , ("Recover", healthyRecoverTx)
      , ("Close", healthyCloseCurrentTx)
      , ("Contest", healthyContestTx)
      ]
      $ \(name, fixture@(tx, inputs)) ->
        it ("preserves the Conway " <> name <> " observation") $ do
          (upgraded, inputs') <- dijkstraFixture fixture
          let expected = Observation.observeHeadTx testNetworkId inputs tx
          expected `shouldNotBe` Observation.NoHeadTx
          Observation.observeHeadTx testNetworkId inputs' upgraded `shouldBe` expected

    it "identifies a deposit by its Dijkstra transaction ID" $ do
      let fixture@(tx, inputs) = genHealthyDepositTx `generateWith` 42
      (upgraded, inputs') <- dijkstraFixture fixture
      Observation.Deposit deposit <- pure $ Observation.observeHeadTx testNetworkId inputs tx
      let Api.TxIn depositId _ = Api.mkTxIn upgraded 0
      Observation.observeHeadTx testNetworkId inputs' upgraded
        `shouldBe` Observation.Deposit deposit{Deposit.depositTxId = depositId}

    forM_
      [ ("Decrement", healthyDecrementTx)
      , ("PartialFanout", healthyPartialFanoutTx)
      , ("Fanout", healthyFanoutTxWithWalletChange)
      , ("FinalPartialFanout", healthyFinalPartialFanoutTx)
      ]
      $ \(name, fixture@(tx, inputs)) ->
        it ("preserves " <> name <> " payouts with their Dijkstra references") $ do
          (upgraded, inputs') <- dijkstraFixture fixture
          let payouts = UTxO.fromList . fmap (first reindex) . UTxO.toList
              reindex (Api.TxIn _ (Api.TxIx ix)) = Api.mkTxIn upgraded ix
              observed = Observation.observeHeadTx testNetworkId inputs' upgraded
          case Observation.observeHeadTx testNetworkId inputs tx of
            Observation.Decrement d@Observation.DecrementObservation{distributedUTxO} ->
              observed `shouldBe` Observation.Decrement d{Observation.distributedUTxO = payouts distributedUTxO}
            Observation.PartialFanout f@Observation.PartialFanoutObservation{distributedOutputs} ->
              observed `shouldBe` Observation.PartialFanout f{Observation.distributedOutputs = payouts distributedOutputs}
            Observation.Fanout f@Observation.FanoutObservation{fanoutUTxO} ->
              observed `shouldBe` Observation.Fanout f{Observation.fanoutUTxO = payouts fanoutUTxO}
            Observation.FinalPartialFanout f@Observation.FanoutObservation{fanoutUTxO} ->
              observed `shouldBe` Observation.FinalPartialFanout f{Observation.fanoutUTxO = payouts fanoutUTxO}
            other -> expectationFailure $ "Expected a payout, got " <> show other

    it "ignores a transaction that failed phase two" $ do
      (tx, inputs) <- dijkstraFixture healthyInitTx
      let failed = Api.fromLedgerTx $ Api.toLedgerTx tx & Ledger.isPhase2ValidTxL .~ Ledger.Phase2Invalid
      Observation.observeHeadTxWithReason testNetworkId inputs failed `shouldBe` (Observation.NoHeadTx, Nothing)

    it "rejects a fanout instead of dropping a Plutus V4 reference script" $ do
      (tx, inputs) <- dijkstraFixture healthyFanoutTx
      let script = Cardano.PlutusScript Cardano.PlutusScriptV4 (Cardano.PlutusScriptSerialised "script")
          ref = Cardano.ReferenceScript Cardano.babbageBasedEra (Cardano.toScriptInAnyLang script)
          addScript output =
            let Cardano.TxOut addr val datum _ = Api.fromLedgerTxOut output
             in toLedgerTxOut $ Cardano.TxOut addr val datum ref
          withScripts = Api.fromLedgerTx $ Api.toLedgerTx tx & Ledger.bodyTxL . Ledger.outputsTxBodyL %~ fmap addScript
      Observation.observeHeadTx testNetworkId inputs withScripts `shouldBe` Observation.NoHeadTx

  describe "Signature validator" $ do
    prop "verifies snapshot multi-signature" prop_verifySnapshotSignatures

  -- Throttled to 20 per-commit for speed; re-run deeply nightly below.
  describe "TxOut hashing" $
    modifyMaxSuccess (const 20) txOutHashingProps
  around_ onlyNightly $
    describe "TxOut hashing (deep) @nightly" $
      modifyMaxSuccess (const nightlyRuns) txOutHashingProps

  describe "Serializing commits" $
    prop "deserializeCommit . serializeCommit === id" prop_serializingCommitRoundtrip

  describe "Init" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyInitTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyInitTx genInitMutation
    it "head output ADA covers worst-case min-UTxO through all contest rounds" $ do
      let (tx, _) = healthyInitTx
          headOut = fromJust $ txOuts' tx !!? 0
          n = length healthyParticipants
          HeadParameters{parties, contestationPeriod, depositPeriod} = healthyHeadParameters
          worstCaseDatum :: TxOutDatum CtxTx
          worstCaseDatum =
            mkTxOutDatumInline $
              Head.Closed
                Head.ClosedDatum
                  { headId = toPlutusCurrencySymbol testPolicyId
                  , parties = map partyToChain parties
                  , contestationPeriod = toChain contestationPeriod
                  , depositPeriod = DP.toChain depositPeriod
                  , version = 0
                  , snapshotNumber = 0
                  , contesters = replicate (n - 1) (PubKeyHash $ toBuiltin $ BS.replicate 28 0)
                  , contestationDeadline = 2_000_000_000_000
                  , accumulatorCommitment =
                      Accumulator.getAccumulatorCommitment $
                        Accumulator.buildFromUTxO @Tx mempty
                  , headAdaOverhead = 0
                  }
          -- minUTxOValue adds maxWord64 internally, so the base must have 0 lovelace
          zeroAdaHead = modifyTxOutValue (filterValue (/= AdaAssetId)) headOut
          worstCaseOut = modifyTxOutDatum (const worstCaseDatum) zeroAdaHead
          worstCaseMinCoin = selectLovelace $ minUTxOValue defaultPParams worstCaseOut
          headCoin = selectLovelace (txOutValue headOut)
      headCoin `shouldSatisfy` (>= worstCaseMinCoin)

  describe "Increment" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyIncrementTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyIncrementTx genIncrementMutation
    prop "rejects incomplete snapshot evidence" $
      propTransactionFailsPhase2 [toErrorCode SignatureVerificationFailed] incrementWithIncompleteSignatures
    it "is not observed as a recover when it also pays out the deposited outputs" $ do
      let (tx, utxo) =
            healthyIncrementTx
              & applyMutation (Changes $ AppendOutput . fromCtxUTxOTxOut <$> UTxO.txOutputs healthyDeposited)
      Observation.observeRecoverTx testNetworkId utxo tx `shouldBe` Nothing
      case Observation.observeHeadTx testNetworkId utxo tx of
        Observation.Increment{} -> pure ()
        other -> expectationFailure $ "Expected Increment observation, got: " <> show other

  describe "Decrement" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyDecrementTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyDecrementTx genDecrementMutation
    prop "rejects incomplete snapshot evidence" $
      propTransactionFailsPhase2 [toErrorCode SignatureVerificationFailed] decrementWithIncompleteSignatures
    it "observes decommit outputs with their produced transaction references" $ do
      let (tx, utxo) = healthyDecrementTx
      case Observation.observeHeadTx testNetworkId utxo tx of
        Observation.Decrement decrementObservation -> do
          let expectedOutputs = maybe [] UTxO.txOutputs $ utxoToDecommit healthySnapshot
          UTxO.toList (Observation.distributedUTxO decrementObservation)
            `shouldBe` zip (Api.mkTxIn tx <$> [1 ..]) expectedOutputs
        other ->
          expectationFailure $ "Expected Decrement observation, got: " <> show other

  describe "Deposit" $ do
    prop "healthy evaluates" $
      forAll genHealthyDepositTx propTransactionEvaluates
    prop "healthy observed" $
      forAll genHealthyDepositTx $ \(tx, _) ->
        isJust $ Observation.observeDepositTx testNetworkId tx
    prop "mutated not observed" $
      forAll genHealthyDepositTx $ \(tx, utxo) ->
        forAll (genDepositMutation (tx, utxo)) $ \SomeMutation{label, mutation} -> do
          let (tx', utxo') = (tx, utxo) & applyMutation mutation
          counterexample ("Mutated transaction: " <> renderTxWithUTxO utxo' tx') $
            property (isNothing $ Observation.observeDepositTx testNetworkId tx')
              & counterexample "Mutated transaction still observed"
              & genericCoverTable [label]
              & checkCoverage

  describe "Recover" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyRecoverTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyRecoverTx genRecoverMutation
    it "recover with invalid redeemer not observed" $ do
      let (tx, utxo) = healthyRecoverTx
      Observation.observeRecoverTx testNetworkId utxo tx `shouldSatisfy` isJust
      case UTxO.toList (resolveInputsUTxO utxo tx) of
        [(depositIn, depositOut)] -> do
          let (tx', utxo') =
                (tx, utxo) & applyMutation (ChangeInput depositIn depositOut (Just $ toScriptData Claim))
          Observation.observeRecoverTx testNetworkId utxo' tx' `shouldBe` Nothing
        inputs -> expectationFailure $ "Expected exactly one deposit input, got: " <> show inputs

    -- Recover is tried before Decrement, Close and Contest in the observer
    -- dispatch and the deposit validator's Recover branch does not care what
    -- else the transaction spends. A head transaction that also recovers an
    -- expired deposit must be observed as that head transaction, never as a
    -- recover, or nodes miss it; for a close that means missing the
    -- contestation window.
    it "a close, contest or decrement that also recovers a deposit is not observed as a recover" $ do
      let (recoverTx, depositUTxO) = healthyRecoverTx
      case UTxO.toList depositUTxO of
        [(depositIn, depositOut)] -> do
          let alsoRecover =
                Changes $
                  AddInput depositIn depositOut (Just $ toScriptData $ Recover 1)
                    : (AppendOutput <$> txOuts' recoverTx)
              cases =
                [ ("close", healthyCloseCurrentTx, \case Observation.Close{} -> True; _ -> False)
                , ("contest", healthyContestTx, \case Observation.Contest{} -> True; _ -> False)
                , ("decrement", healthyDecrementTx, \case Observation.Decrement{} -> True; _ -> False)
                ]
              failures = flip mapMaybe cases $ \(name, healthyTx, isExpected) ->
                let (tx, utxo) = healthyTx & applyMutation alsoRecover
                    observation = Observation.observeHeadTx testNetworkId utxo tx
                 in case Observation.observeRecoverTx testNetworkId utxo tx of
                      Just recovered -> Just $ name <> ": observed as a recover: " <> show recovered
                      Nothing
                        | isExpected observation -> Nothing
                        | otherwise -> Just $ name <> ": expected a " <> name <> " observation, got: " <> show observation
          unless (null failures) $ expectationFailure $ intercalate "\n" failures
        inputs -> expectationFailure $ "Expected exactly one deposit input, got: " <> show inputs

    -- Deposit is the one observer that matches on shape alone: a deposit-script
    -- output at index 0 whose datum and value agree, in a transaction with an
    -- upper validity bound. A fanout distributes L2 outputs from index 0, and
    -- anyone can create such an output on L2, so a fanout posted with an upper
    -- bound was observed as a deposit and the fanout itself missed, leaving
    -- every node closed. No transaction spending a head output is a deposit.
    it "a head transaction whose first output is deposit-shaped is not observed as a deposit" $ do
      let depositShaped = fromCtxUTxOTxOut $ mkDepositOutput testNetworkId testHeadId healthyDeposited healthyDeadline
          depositShapedFirst (healthy, utxo) =
            (healthy, utxo)
              & applyMutation
                ( Changes
                    [ ChangeOutput 0 depositShaped
                    , ChangeValidityInterval (fst $ Api.fromLedgerValidityInterval $ Api.toLedgerTx healthy ^. Ledger.bodyTxL . Ledger.vldtTxBodyL, Api.TxValidityUpperBound 10_000_000)
                    ]
                )
          isDeposit = \case Observation.Deposit{} -> True; _ -> False
          cases =
            [ ("increment", healthyIncrementTx, Nothing)
            , ("decrement", healthyDecrementTx, Nothing)
            , ("close", healthyCloseCurrentTx, Nothing)
            , ("contest", healthyContestTx, Nothing)
            , ("partial fanout", healthyPartialFanoutTx, Nothing)
            , ("fanout", healthyFanoutTx, Just $ \case Observation.Fanout{} -> True; _ -> False)
            , ("final partial fanout", healthyFinalPartialFanoutTx, Just $ \case Observation.FinalPartialFanout{} -> True; _ -> False)
            ]
          failures = flip mapMaybe cases $ \(name, healthyTx, mIsExpected) ->
            let (tx, utxo) = depositShapedFirst healthyTx
                observation = Observation.observeHeadTx testNetworkId utxo tx
             in if isDeposit observation
                  then Just $ name <> ": observed as a deposit"
                  else case mIsExpected of
                    Just isExpected | not (isExpected observation) -> Just $ name <> ": expected a " <> name <> " observation, got: " <> take 120 (show observation)
                    _ -> Nothing
      unless (null failures) $ expectationFailure $ intercalate "\n" failures

  describe "CloseInitial" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyCloseInitialTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyCloseInitialTx genCloseInitialMutation
    prop "is rejected once the head moved past version 0" $
      propTransactionFailsEvaluation healthyCloseInitialAfterIncrementTx
  describe "CloseUnused" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyCloseCurrentTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyCloseCurrentTx genCloseCurrentMutation
  describe "CloseUsed" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyCloseOutdatedTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyCloseOutdatedTx genCloseOutdatedMutation
    prop "closes a stale snapshot with nothing pending as CloseUsed" $
      propTransactionEvaluates healthyCloseOutdatedNoPendingTx
  describe "CloseCommitUnused" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyCloseCommitPendingTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyCloseCommitPendingTx genCloseCommitUnusedMutation
  describe "CloseCommitUsed" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyCloseCommitAppliedTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyCloseCommitAppliedTx genCloseCommitUsedMutation
  describe "CloseAny" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyCloseAnyTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyCloseAnyTx genCloseAnyMutation

  describe "ContestUnused" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyContestTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyContestTx genContestMutation
  describe "ContestDecommit (pending, ContestUnused)" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyContestTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyContestTx genContestDecMutation
  describe "ContestUsed (decommit paid out before close)" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyContestUsedTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyContestUsedTx genContestUsedMutation
  describe "ContestCommit" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyContestIncTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyContestIncTx genContestIncMutation

  describe "Fanout" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyFanoutTx
    prop "observes all available payouts when the redeemer count exceeds the output count" $
      let (tx, _) = healthyFanoutTx
       in case Api.findRedeemerSpending @Head.Input tx FanOut.healthyHeadInput of
            Just redeemer@Head.Fanout{} ->
              let larger = redeemer{Head.numberOfFanoutOutputs = toInteger (length $ txOuts' tx) + 1}
                  change = ChangeInput FanOut.healthyHeadInput FanOut.healthyHeadOutput (Just $ toScriptData larger)
                  fixture@(tx', inputs) = applyMutation change healthyFanoutTx
               in case Observation.observeHeadTx testNetworkId inputs tx' of
                    Observation.Fanout Observation.FanoutObservation{fanoutUTxO}
                      | fanoutUTxO == Api.utxoFromTx tx' -> propTransactionEvaluates fixture
                    other -> counterexample ("Missing fanout payouts: " <> show other) False
            other -> counterexample ("Expected a Fanout redeemer: " <> show other) False
    prop "accepts trailing wallet change output" $
      propTransactionEvaluates healthyFanoutTxWithWalletChange
    prop "does not survive random adversarial mutations" $
      propMutation healthyFanoutTx genFanoutMutation
    -- Before the redeemer's output count was taken from the same union the
    -- membership proof covers, this failed phase-2 with FanoutUTxOHashMismatch
    -- (H39): the count was a sum over the three sets, one more than the proof
    -- covered.
    prop "stays valid when the fanout sets share a TxIn" $
      propTransactionEvaluates fanoutTxWithOverlappingSets
  describe "PartialFanout" $ do
    prop "is healthy (from Closed)" $
      propTransactionEvaluates healthyPartialFanoutTx
    prop "is healthy (from FanoutProgress)" $
      propTransactionEvaluates healthyIntermediatePartialFanoutTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyPartialFanoutTx genPartialFanoutMutation
    prop "evaluates with duplicate UTxO outputs" $
      -- Two distinct UTxOs with identical TxOut content (same address + value) must
      -- be fanned out correctly. Currently fails due to accumulator deduplication.
      propTransactionEvaluates healthyPartialFanoutTxWithDuplicates
    prop "recovers selected funds despite an unburned token (#2334)" $
      -- A foreign token the head cannot burn blocks the final (token-burning) fanout,
      -- but a partial step still distributes the selected UTxOs, so funds are
      -- recoverable via selection regardless of the stuck token.
      propTransactionEvaluates healthyPartialFanoutTxWithUnburnedToken
    prop "rejects distributing a pre-settled output (GHSA-f825-9gwc-h5xq)" $
      -- Regression: the distributed output is a snapshot member whose value
      -- already left the head (a decommit paid out before close). Before the fix
      -- the closed datum committed to the whole snapshot set, so this step paid
      -- it a second time out of the pool backing everyone else's outputs and
      -- left the final step's strict value equation unsatisfiable (theft and
      -- lockout). Close now stores the accumulator over the owed set only, so the
      -- output is not a member.
      propTransactionFailsPhase2 [toErrorCode PartialFanoutMembershipFailed] presettledFanoutAttackTx
    prop "rejects distributing a pre-settled output from FanoutProgress (GHSA-f825-9gwc-h5xq)" $
      -- Same drain posted mid-fanout.
      propTransactionFailsPhase2 [toErrorCode PartialFanoutMembershipFailed] presettledFanoutAttackFromProgressTx
    prop "closes with CloseUsed after a settled decommit" $
      -- The close the fixtures above are derived from must itself be valid,
      -- otherwise they would exercise a closed state no head can reach.
      propTransactionEvaluates presettledCloseTx
    prop "accepts distributing live outputs after a settled decommit" $
      -- A head closed after a settled decommit must still validate partial
      -- fanouts of its live outputs.
      propTransactionEvaluates liveFanoutWithPresettledTx
    it "uses exactly the state token and one participation token per participant in every fixture" $ do
      let canonicalHeadOutput :: TxOut CtxUTxO
          canonicalHeadOutput =
            mkHeadOutput
              testNetworkId
              testPolicyId
              (verificationKeyToOnChainId <$> PartialFanout.healthyParticipants)
              Api.TxOutDatumNone
          expectedTokens =
            headTokensFromValue
              (mkHeadTokenScript testSeedInput)
              (txOutValue canonicalHeadOutput)
          fixtureTransactions =
            [ healthyPartialFanoutTx
            , healthyIntermediatePartialFanoutTx
            , healthyPartialFanoutTxWithUnburnedToken
            , presettledCloseTx
            ]
          findHeadInput (tx, lookupUTxO) =
            List.find
              (\output -> Api.selectAsset (txOutValue output) (AssetId testPolicyId hydraHeadV2AssetName) == 1)
              (UTxO.txOutputs $ resolveInputsUTxO lookupUTxO tx)
      forM_ fixtureTransactions $ \fixture ->
        case findHeadInput fixture of
          Nothing -> expectationFailure "fixture has no input carrying the head state token"
          Just output ->
            headTokensFromValue (mkHeadTokenScript testSeedInput) (txOutValue output)
              `shouldBe` expectedTokens

  describe "Fanout snapshot identity" $ do
    it "uses three live outputs" $
      UTxO.size liveUTxO `shouldBe` 3
    it "substitutes one excluded output" $
      UTxO.size excludedUTxO `shouldBe` 1
    it "preserves the total value under substitution" $
      UTxO.totalValue liveUTxO `shouldBe` UTxO.totalValue substitutedFullUTxO
    it "substitutes different output content" $
      UTxO.txOutputs victimUTxO `shouldNotBe` UTxO.txOutputs excludedUTxO
    forM_ fanoutIdentityScenarios $ \FanoutIdentityScenario{scenarioName, validClose, validFullFanout, substitutedFullFanout, validPartialFromClosed, substitutedPartialFromClosed, validPartialFromProgress, substitutedPartialFromProgress, validFinalPartialFanout, substitutedFinalPartialFanout} ->
      describe scenarioName $ do
        prop "accepts the close transaction used by the fanout fixtures" $
          propTransactionEvaluates validClose
        prop "accepts an honest full fanout" $
          propTransactionEvaluates validFullFanout
        prop "rejects equal-value substitution in a full fanout" $
          propTransactionFailsPhase2 [toErrorCode FanoutUTxOHashMismatch] substitutedFullFanout
        prop "accepts an honest partial fanout from Closed" $
          propTransactionEvaluates validPartialFromClosed
        prop "rejects equal-value substitution in a partial fanout from Closed" $
          propTransactionFailsPhase2 [toErrorCode PartialFanoutMembershipFailed] substitutedPartialFromClosed
        prop "accepts an honest partial fanout from FanoutProgress" $
          propTransactionEvaluates validPartialFromProgress
        prop "rejects equal-value substitution in a partial fanout from FanoutProgress" $
          propTransactionFailsPhase2 [toErrorCode PartialFanoutMembershipFailed] substitutedPartialFromProgress
        prop "accepts an honest final partial fanout" $
          propTransactionEvaluates validFinalPartialFanout
        prop "rejects equal-value substitution in a final partial fanout" $
          propTransactionFailsPhase2 [toErrorCode FinalPartialFanoutMembershipFailed] substitutedFinalPartialFanout
  describe "FinalPartialFanout" $ do
    prop "is healthy" $
      propTransactionEvaluates healthyFinalPartialFanoutTx
    prop "does not survive random adversarial mutations" $
      propMutation healthyFinalPartialFanoutTx genFinalPartialFanoutMutation

--
-- Properties
--

prop_serializingCommitRoundtrip :: Property
prop_serializingCommitRoundtrip =
  forAllBlind (List.head . UTxO.toList <$> genUTxOSized 1) $ \singleUTxO ->
    let serialized = Commit.serializeCommit singleUTxO
        deserialized = serialized >>= Commit.deserializeCommit (toShelleyNetwork testNetworkId)
     in case deserialized of
          Just actual -> actual === singleUTxO
          Nothing ->
            property False
              & counterexample "roundtrip returned Nothing"
              & counterexample ("Serialized: " <> show serialized)
              & counterexample ("Deserialized: " <> show deserialized)

prop_consistentOnAndOffChainHashOfTxOuts :: Property
prop_consistentOnAndOffChainHashOfTxOuts =
  -- NOTE: We only generate shelley addressed txouts because they are left out
  -- of the plutus script context in 'txInfoOut'.
  forAllShrink genUTxOWithSimplifiedAddresses shrinkUTxO $ \(utxo :: UTxO) ->
    let plutusTxOuts =
          rights $
            zipWith
              (\ix o -> transTxOutV2 (TxOutFromOutput $ Ledger.TxIx ix) $ toLedgerTxOut o)
              [0 ..]
              txOuts
        txOuts = map snd . sortOn fst $ UTxO.toList utxo
     in (hashUTxO @Tx utxo === fromBuiltin (OnChain.hashTxOuts plutusTxOuts))
          & counterexample ("Plutus: " <> show plutusTxOuts)
          & counterexample ("Ledger: " <> show txOuts)

prop_consistentHashPreSerializedCommits :: Property
prop_consistentHashPreSerializedCommits =
  forAllShrink genUTxOWithSimplifiedAddresses shrinkUTxO $ \(utxo :: UTxO) ->
    let unsortedUTxOPairs = UTxO.toList utxo
        toFanoutTxOuts = mapMaybe (toPlutusTxOut . snd) $ sortOn fst unsortedUTxOPairs
        serializedCommits = mapMaybe Commit.serializeCommit unsortedUTxOPairs
        hashedCommits = OnChain.hashPreSerializedCommits serializedCommits
        hashedTxOuts = OnChain.hashTxOuts toFanoutTxOuts
     in hashedCommits
          === hashedTxOuts
          & counterexample ("Hashed commits: " <> decodeUtf8 (Base16.encode $ fromBuiltin hashedCommits))
          & counterexample ("Hashed txOuts: " <> decodeUtf8 (Base16.encode $ fromBuiltin hashedTxOuts))
          & counterexample ("Serialized commits: " <> show serializedCommits)
          & counterexample ("To fanout txOuts: " <> show toFanoutTxOuts)

prop_hashingCaresAboutOrderingOfTxOuts :: Property
prop_hashingCaresAboutOrderingOfTxOuts =
  forAllShrink genUTxOWithSimplifiedAddresses shrinkUTxO $ \(utxo :: UTxO) ->
    (UTxO.size utxo > 1) ==>
      let plutusTxOuts =
            rights $
              zipWith
                (\ix o -> transTxOutV2 (TxOutFromOutput $ Ledger.TxIx ix) $ toLedgerTxOut o)
                [0 ..]
                txOuts
          txOuts = snd <$> UTxO.toList utxo
       in forAll (shuffle plutusTxOuts) $ \shuffledTxOuts ->
            (shuffledTxOuts /= plutusTxOuts) ==>
              let hashed = OnChain.hashTxOuts plutusTxOuts
                  hashShuffled = OnChain.hashTxOuts shuffledTxOuts
               in (hashed =/= hashShuffled)
                    & counterexample ("Plutus: " <> show plutusTxOuts)
                    & counterexample ("Shuffled: " <> show shuffledTxOuts)

prop_verifySnapshotSignatures :: Property
prop_verifySnapshotSignatures =
  forAll arbitrary $ \(snapshot@Snapshot{headId, number, version, accumulator, appliedAccumulator, utxoToDecommit} :: Snapshot Tx) ->
    forAll (resize 3 arbitrary) $ \sks ->
      let parties = deriveParty <$> sks
          onChainParties = partyToChain <$> parties
          signatures = toPlutusSignatures $ aggregate [sign sk snapshot | sk <- sks]
          snapshotNumber = toInteger number
          snapshotVersion = toInteger version
       in verifySnapshotSignature onChainParties (headIdToCurrencySymbol headId, snapshotVersion, snapshotNumber, toBuiltin (Accumulator.getAccumulatorHash accumulator), toBuiltin (Accumulator.getAccumulatorHash appliedAccumulator), toBuiltin (hashUTxO @Tx (fromMaybe mempty utxoToDecommit)), toBuiltin (commitOutputsHash snapshot)) signatures
            & counterexample ("headId: " <> toString (serialiseToRawBytesHexText headId))
            & counterexample ("version: " <> show snapshotVersion)
            & counterexample ("number: " <> show snapshotNumber)
            & counterexample ("off-chain message: " <> show (Base16.encode $ getSignableRepresentation snapshot))
            & counterexample ("signatures: " <> show signatures)
