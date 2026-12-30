{-# LANGUAGE DuplicateRecordFields #-}

module Hydra.Chain.Direct.HandlersSpec where

import Hydra.Prelude hiding (label)

import Control.Concurrent.Class.MonadSTM (MonadSTM (..))
import Control.Tracer (nullTracer)
import Control.Tracer.JSON (Envelope (message), traceInTVar)
import Hydra.Cardano.Api (
  BlockHeader (..),
  ChainPoint (..),
  CtxUTxO,
  EraHistory (..),
  ExecutionUnits (..),
  ScriptExecutionError (..),
  ScriptWitnessIndex (..),
  SerialiseAsCBOR (serialiseToCBOR),
  SlotNo (..),
  Tx,
  TxIn,
  TxIx (..),
  TxOut,
  UTxO,
  calculateMinimumUTxO,
  fromCtxUTxOTxOut,
  fromLedgerTx,
  fromLedgerValidityInterval,
  getChainPoint,
  getTxBody,
  getTxId,
  lovelaceToValue,
  mkTxIn,
  modifyTxOutValue,
  negateValue,
  selectLovelace,
  shelleyBasedEra,
  toLedgerExUnits,
  toLedgerTx,
  txOuts',
  utxoFromTx,
  pattern TxIn,
  pattern TxValidityUpperBound,
 )
import Hydra.Cardano.Api.Gen (genTxIn)
import Test.Gen.Cardano.Api.Typed (genBlockHeader)
import Test.QuickCheck.Hedgehog (hedgehog)

import Cardano.Api qualified as Api
import Cardano.Api.UTxO qualified as UTxO
import Cardano.Ledger.Api (IsPhase2Valid (..), bodyTxL, isPhase2ValidTxL, ppMaxTxExUnitsL, ppMaxTxSizeL, vldtTxBodyL)
import Cardano.Ledger.Api qualified as L1
import Cardano.Ledger.Api.PParams (emptyPParams)
import Cardano.Ledger.Shelley.API qualified as Ledger
import Cardano.Slotting.EpochInfo (fixedEpochInfo)
import Cardano.Slotting.Slot (EpochSize (..))
import Cardano.Slotting.Time (mkSlotLength)
import Control.Lens ((.~), (^.))
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.SOP.NonEmpty (NonEmpty (NonEmptyOne))
import Data.Sequence.Strict qualified as StrictSeq
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Hydra.Cardano.Api qualified as Cardano
import Hydra.Chain (Chain (draftDepositTx, postTx, submitTx), ChainEvent (..), OnChainTx (..), PostChainTx (..), PostTxError (..), currentState, initHistory, maximumNumberOfParties)
import Hydra.Chain.Backend (L1Parameters (..))
import Hydra.Chain.ChainState (chainStateSlot)
import Hydra.Chain.Direct.Handlers (
  CardanoChainLog (..),
  ChainSyncHandler (..),
  FanoutChunkSource (..),
  GetTimeHandle,
  L1Tx (..),
  Submission (..),
  SubmissionResult (..),
  TimeConversionException (..),
  canBeVerifiedOnChain,
  chainSyncHandler,
  conwaySubmission,
  finalizeTxWith,
  findFittingFanoutTx,
  findLargestFitting,
  fitsTx,
  getLatest,
  history,
  mkChain,
  newLocalChainState,
  prepareTxToPost,
  pushNew,
  rejectOversizedDeposit,
  rejectUnobservableDeposit,
  submissionError,
  submitSigned,
  upgradeUTxO,
 )
import Hydra.Chain.Direct.State (
  ChainContext (..),
  ChainStateAt (..),
  ClosedState (..),
  HydraContext (..),
  OpenState (..),
  chainSlotFromPoint,
  ctxNetworkId,
  getKnownUTxO,
  initialChainState,
  initialize,
 )
import Hydra.Chain.Direct.TimeHandle (TimeHandle (..), TimeHandleParams (..), mkTimeHandle)
import Hydra.Chain.Direct.Wallet (ErrCoverFee (ErrNoFuelUTxOFound), TinyWallet (..), coverFee_)
import Hydra.Data.ContestationPeriod qualified as OnChain
import Hydra.Ledger.Cardano (asConwayTx, compatibleUTxO, l1TxId)
import Hydra.Ledger.Cardano.Evaluate (EvaluationError (..), EvaluationReport, evaluateTxWith)
import Hydra.Ledger.Cardano.Time (slotNoToUTCTime)
import Hydra.Tx (CommitBlueprintTx (..), ConfirmedSnapshot (..), HeadId, mkHeadId, mkSimpleBlueprintTx, txInToHeadSeed)
import Hydra.Tx.Accumulator (deployedFanoutBatchSize)
import Hydra.Tx.ContestationPeriod (ContestationPeriod)
import Hydra.Tx.Deposit (DepositDeadline (..), observeDepositTx)
import Hydra.Tx.Observe (InitObservation (..), NotAnInitReason (..), observeInitTx)
import Hydra.Tx.Snapshot (Snapshot (number), getSnapshot)
import Ouroboros.Consensus.Block (GenesisWindow (..))
import Ouroboros.Consensus.HardFork.History (EraEnd (..), EraParams (..), EraSummary (..), SafeZone (..), Summary (Summary), initBound, mkInterpreter, pattern NoPerasEnabled)
import System.IO.Error (ioeGetErrorString, userError)
import Test.Hydra.Chain ()
import Test.Hydra.Chain.Direct.State (
  ctxHeadParameters,
  ctxParticipants,
  deriveChainContexts,
  genChainStateWithTx,
  genClosedStateForFanout,
  genClosedStateForFanoutOfSize,
  genDepositTx,
  genDepositTxWith,
  genHydraContext,
  genHydraContextFor,
  genIncrementTxWithSnapshot,
  genStOpen,
  observeClose,
  partialFanout,
  pickChainContext,
  unsafeClose,
  unsafeFanout,
 )
import Test.Hydra.Chain.Direct.State qualified as Transition
import Test.Hydra.Chain.Direct.TimeHandle (genTimeParams)
import Test.Hydra.Ledger.Cardano.Fixtures (eraHistoryWithHorizonAt, eraHistoryWithoutHorizon, evaluateTx, maxTxSize, pparamsWithMainnetValueLimit)
import Test.Hydra.Node.Fixture qualified as Fixture
import Test.Hydra.Prelude
import Test.Hydra.Tx.Deposit (depositTx)
import Test.Hydra.Tx.Fixture (defaultPParams, dperiod)
import Test.Hydra.Tx.Gen (genConfirmedSnapshot, genUTxOAdaOnlyOfSize, genUTxOWithUniquePolicyTokensOfSize, genValidityBoundsFromContestationPeriod)
import Test.Hydra.Tx.Mutation (Mutation (ChangeOutput), applyMutation, modifyInlineDatum, replaceContestationPeriod)
import Test.Hydra.Tx.Utils (splitUTxO)
import Test.QuickCheck (
  NonNegative (..),
  Positive (..),
  choose,
  chooseEnum,
  conjoin,
  counterexample,
  cover,
  elements,
  forAll,
  forAllBlind,
  generate,
  label,
  listOf,
  oneof,
  property,
  suchThat,
  withMaxSuccess,
  (===),
 )
import Test.QuickCheck.Monadic (
  assert,
  monadicIO,
  monitor,
  pick,
  run,
  stop,
 )

genTimeHandleWithSlotInsideHorizon :: Gen (TimeHandle, SlotNo)
genTimeHandleWithSlotInsideHorizon = do
  TimeHandleParams{systemStart, eraHistory, horizonSlot, currentSlot} <- genTimeParams
  let timeHandle = mkTimeHandle currentSlot systemStart eraHistory
  pure (timeHandle, horizonSlot - 1)

genTimeHandleWithSlotPastHorizon :: Gen (TimeHandle, SlotNo)
genTimeHandleWithSlotPastHorizon = do
  TimeHandleParams{systemStart, eraHistory, horizonSlot, currentSlot} <- genTimeParams
  let timeHandle = mkTimeHandle currentSlot systemStart eraHistory
  pure (timeHandle, horizonSlot + 1)

spec :: Spec
spec = do
  describe "prepareTxToPost increment" $ do
    forM_
      [ ("caps the bound at a fractional deposit deadline", 300, 1169.417, 1169)
      , ("accepts a deadline exactly on a slot boundary", 300, 1169, 1169)
      , ("accepts a deadline leaving exactly one future valid slot", 300, 1002, 1002)
      , ("accepts a deadline equal to the normal upper bound", 300, 1200, 1200)
      , ("preserves the normal upper bound for a distant deadline", 300, 1600, 1200)
      , ("preserves a contestation period shorter than the grace time", 60, 1600, 1060)
      , ("accepts a contestation period leaving one future valid slot", 2, 1600, 1002)
      ]
      $ \(name, contestationPeriod, deadlineSeconds, expectedSlot) ->
        it name $ do
          (cctx, spendableUTxO, post, depositHeadId) <- generate $ genIncrementToPost contestationPeriod (posixSecondsToUTCTime deadlineSeconds)
          -- Competing deposits on both sides of the selected input catch
          -- implementations that pick the first or last deposit in the UTxO.
          otherUTxO <- generate $ genUTxOAdaOnlyOfSize 1
          let otherDeposit = depositTx Fixture.testNetworkId Fixture.pparams depositHeadId (mkSimpleBlueprintTx otherUTxO) 900 (posixSecondsToUTCTime 1050) Nothing
              otherOutput = fromJust $ UTxO.resolveTxIn (mkTxIn otherDeposit 0) (utxoFromTx otherDeposit)
              firstInput = TxIn "0000000000000000000000000000000000000000000000000000000000000000" (TxIx 0)
              lastInput = TxIn "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff" (TxIx 0)
              competingDeposits = UTxO.fromList [(firstInput, otherOutput), (lastInput, otherOutput)]
              spendableWithCompetitors = spendableUTxO <> competingDeposits
          UTxO.toList spendableUTxO `shouldSatisfy` all (\(input, _) -> firstInput < input && input < lastInput)
          tx <- atomically $ prepareTxToPost incrementTimeHandle cctx spendableWithCompetitors post
          snd (fromLedgerValidityInterval $ toLedgerTx tx ^. bodyTxL . vldtTxBodyL) `shouldBe` TxValidityUpperBound expectedSlot
          shouldEvaluateScripts $ evaluateTx tx (spendableWithCompetitors <> getKnownUTxO cctx)

    it "rounds a fractional deadline down with 0.1-second slots" $ do
      (cctx, spendableUTxO, post, _) <- generate $ genIncrementToPost 300 (posixSecondsToUTCTime 1169.417)
      tx <- atomically $ prepareTxToPost subsecondIncrementTimeHandle cctx spendableUTxO post
      snd (fromLedgerValidityInterval $ toLedgerTx tx ^. bodyTxL . vldtTxBodyL) `shouldBe` TxValidityUpperBound 11694
      slotToUTCTime subsecondIncrementTimeHandle 11694 `shouldBe` Right (posixSecondsToUTCTime 1169.4)
      let epochInfo = fixedEpochInfo (EpochSize 1) (mkSlotLength 0.1)
      shouldEvaluateScripts $ evaluateTxWith Fixture.systemStart epochInfo Fixture.pparams tx (spendableUTxO <> getKnownUTxO cctx)

    it "caps the bound before converting a grace time beyond the horizon" $ do
      let timeHandle = mkTimeHandle 1000 Fixture.systemStart (eraHistoryWithHorizonAt 1180)
      slotFromUTCTime timeHandle (posixSecondsToUTCTime 1200) `shouldSatisfy` isLeft
      slotFromUTCTime timeHandle (posixSecondsToUTCTime 1169.417) `shouldBe` Right 1169
      (cctx, spendableUTxO, post, _) <- generate $ genIncrementToPost 300 (posixSecondsToUTCTime 1169.417)
      tx <- atomically $ prepareTxToPost timeHandle cctx spendableUTxO post
      snd (fromLedgerValidityInterval $ toLedgerTx tx ^. bodyTxL . vldtTxBodyL) `shouldBe` TxValidityUpperBound 1169
      shouldEvaluateScripts $ evaluateTx tx (spendableUTxO <> getKnownUTxO cctx)

    it "rejects a contestation period with no future valid slot" $ do
      (cctx, spendableUTxO, post, _) <- generate $ genIncrementToPost 1 (posixSecondsToUTCTime 1600)
      atomically (prepareTxToPost incrementTimeHandle cctx spendableUTxO post)
        `shouldThrow` \(err :: PostTxError Tx) -> case err of
          FailedToConstructIncrementTx{failureReason} -> "IncrementValidityExpired" `Text.isInfixOf` failureReason
          _ -> False

    forM_ [999, 1000, 1000.417, 1001, 1001.417] $ \deadlineSeconds ->
      it ("rejects a deadline with no remaining valid slot: " <> show deadlineSeconds) $ do
        (cctx, spendableUTxO, post, _) <- generate $ genIncrementToPost 300 (posixSecondsToUTCTime deadlineSeconds)
        atomically (prepareTxToPost incrementTimeHandle cctx spendableUTxO post)
          `shouldThrow` \(err :: PostTxError Tx) -> case err of
            FailedToConstructIncrementTx{failureReason} -> "IncrementValidityExpired" `Text.isInfixOf` failureReason
            _ -> False

  describe "prepareTxToPost contest" $ do
    forM_
      [ ("caps the bound at the contestation deadline", 100, 0)
      , ("preserves the normal upper bound for a distant deadline", 250, 50)
      ]
      $ \(name, slotsLeft, expectedSlotsBeforeDeadline) ->
        it name $ do
          (cctx, spendableUTxO, post, deadlineSlot) <- generateContestToPost
          let timeHandle = mkTimeHandle (deadlineSlot - slotsLeft) Fixture.systemStart eraHistoryWithoutHorizon
          tx <- atomically $ prepareTxToPost timeHandle cctx spendableUTxO post
          snd (fromLedgerValidityInterval $ toLedgerTx tx ^. bodyTxL . vldtTxBodyL)
            `shouldBe` TxValidityUpperBound (deadlineSlot - expectedSlotsBeforeDeadline)
          shouldEvaluateScripts $ evaluateTx tx (spendableUTxO <> getKnownUTxO cctx)

    forM_
      [ ("rejects a deadline leaving no future valid slot", subtract 1)
      , ("rejects a deadline that has passed", (+ 5))
      ]
      $ \(name, currentSlotFor) ->
        it name $ do
          (cctx, spendableUTxO, post, deadlineSlot) <- generateContestToPost
          let timeHandle = mkTimeHandle (currentSlotFor deadlineSlot) Fixture.systemStart eraHistoryWithoutHorizon
          atomically (prepareTxToPost timeHandle cctx spendableUTxO post)
            `shouldThrow` \(err :: PostTxError Tx) -> case err of
              FailedToConstructContestTx{failureReason} -> "ContestValidityExpired" `Text.isInfixOf` failureReason
              _ -> False

  describe "chainSyncHandler" $ do
    prop "roll forward results in Tick events" $
      monadicIO $ do
        (timeHandle, slot) <- pickBlind genTimeHandleWithSlotInsideHorizon
        TestBlock header txs <- pickBlind $ genBlockAt slot []

        chainContext <- pickBlind arbitrary
        chainState <- pickBlind arbitrary

        (handler, getEvents) <- run $ recordEventsHandler chainContext chainState (const $ pure timeHandle)

        run $ onRollForward handler header txs

        events <- run getEvents
        monitor $ counterexample ("events: " <> show events)

        expectedUTCTime <-
          run $
            either (failure . ("Time conversion failed: " <>) . toString) pure $
              slotToUTCTime timeHandle slot
        let (BlockHeader _ blockHash _) = header
        void . stop $ events === [Tick expectedUTCTime (ChainPoint slot blockHash)]

    prop "roll forward fails with outdated TimeHandle" $
      monadicIO $ do
        (timeHandle, slot) <- pickBlind genTimeHandleWithSlotPastHorizon
        TestBlock header txs <- pickBlind $ genBlockAt slot []

        chainContext <- pickBlind arbitrary
        chainState <- pickBlind arbitrary
        localChainState <- run $ newLocalChainState chainState
        let chainSyncCallback :: ChainEvent Tx -> IO ()
            chainSyncCallback = const $ failure "Unexpected callback"
            handler =
              chainSyncHandler
                nullTracer
                chainSyncCallback
                (const $ pure timeHandle)
                chainContext
                localChainState
        run $
          onRollForward handler header txs
            `shouldThrow` \TimeConversionException{slotNo} -> slotNo == slot

    prop "emits observations before Tick within the same block" . monadicIO $ do
      -- Ordering matters: 'onOpenChainTick' in HeadLogic uses the post-observation
      -- state to decide whether to broadcast the next 'ReqSn'. If Tick fired
      -- before the in-block observation (e.g. 'OnIncrementTx' that bumps the
      -- snapshot version), followers would receive a 'ReqSn' carrying the new
      -- version while their local version is still stale, causing
      -- 'ReqSvNumberInvalid'.
      (ctx, st, utxo', tx, transition) <- pick genChainStateWithTx
      let utxo = getKnownUTxO st <> utxo'
      TestBlock header txs <- pickBlind $ genBlockAt 1 [tx]
      timeHandle <- pickBlind arbitrary
      monitor (label $ show transition)

      (handler, getEvents) <-
        run $
          recordEventsHandler
            ctx
            ChainStateAt{spendableUTxO = utxo, recordedAt = Nothing}
            (const $ pure timeHandle)

      run $ onRollForward handler header txs

      events <- run getEvents
      monitor $ counterexample ("events (insertion-order reversed): " <> show events)

      let tag :: ChainEvent Tx -> String
          tag = \case
            Observation{} -> "obs"
            Tick{} -> "tick"
            Rollback{} -> "roll"
            PostTxError{} -> "err"
          callOrder = reverse events
          pattern' = intercalate "," (map tag callOrder)
      -- 'genChainStateWithTx' does not always produce an observable tx; in those
      -- cases we just see a single "tick". When an observation does occur, it
      -- must precede the Tick: pattern shape is "obs*,tick".
      void . stop $ pattern' `shouldSatisfy` (`elem` ["tick", "obs,tick"])

    it "rejects an unsupported deposit output but tolerates unsupported change" $ do
      (ctx, _, _, tx) <- generate $ genDepositTx 1
      cctx <- generate $ pickChainContext ctx
      upgraded <- either (failure . show) pure $ L1.upgradeTx @L1.DijkstraEra $ toLedgerTx tx
      TestBlock header _ <- generate $ genBlockAt 1 []
      [deposit] <- pure $ toList $ upgraded ^. bodyTxL . L1.outputsTxBodyL
      let Api.TxOut addr val datum _ = Cardano.fromLedgerTxOut @Api.DijkstraEra deposit
          script = Api.PlutusScript Api.PlutusScriptV4 (Api.PlutusScriptSerialised "script")
          ref = Api.ReferenceScript Api.babbageBasedEra (Api.toScriptInAnyLang script)
          unsupported = Cardano.toLedgerTxOut $ Api.TxOut addr val datum ref
          withOutputs outs = fromLedgerTx @Api.DijkstraEra $ upgraded & bodyTxL . L1.outputsTxBodyL .~ StrictSeq.fromList outs
          invalid = withOutputs [unsupported]
          valid = withOutputs [deposit, unsupported]
          timeHandle = mkTimeHandle 2 Fixture.systemStart eraHistoryWithoutHorizon
      asConwayTx valid `shouldSatisfy` isLeft
      (handler, getEvents) <- recordEventsHandler cctx initialChainState (const $ pure timeHandle)
      onRollForward handler header [invalid, valid]
      [Tick{}, Observation{observedTx = OnDepositTx{}, newChainState}] <- getEvents
      UTxO.inputSet (spendableUTxO newChainState) `shouldBe` fromList [mkTxIn valid 0]

    it "replays a Dijkstra close after rollback to a Conway open Head" $ do
      (ctx, open, extra, tx, _) <- generate $ Transition.genCloseTx 1
      upgraded <- either (failure . show) pure $ L1.upgradeTx @L1.DijkstraEra $ toLedgerTx tx
      TestBlock openHeader _ <- generate $ genBlockAt 1 []
      TestBlock closeHeader _ <- generate $ genBlockAt 2 []
      TestBlock replacement _ <- generate $ genBlockAt 3 []
      let point = getChainPoint openHeader
          original = ChainStateAt (getKnownUTxO open <> extra) (Just point)
          close = fromLedgerTx @Api.DijkstraEra upgraded
          timeHandle = mkTimeHandle 3 Fixture.systemStart eraHistoryWithoutHorizon
      (handler, getEvents) <- recordEventsHandler ctx original (const $ pure timeHandle)
      onRollForward handler closeHeader [close]
      onRollBackward handler point
      onRollForward handler replacement [close]
      [Observation{observedTx = closed@OnCloseTx{}, newChainState}, Tick{}, Rollback{rolledBackChainState}, replay, Tick{}] <- reverse <$> getEvents
      rolledBackChainState `shouldBe` original
      replay `shouldBe` Observation closed newChainState{recordedAt = Just (getChainPoint replacement)}
      UTxO.resolveTxIn (mkTxIn close 0) (spendableUTxO newChainState) `shouldSatisfy` isJust

    prop "observes valid transactions onRollForward" . monadicIO $ do
      -- Generate a state and related transaction and a block containing it
      (ctx, st, utxo', tx, transition) <- pick genChainStateWithTx
      let utxo = getKnownUTxO st <> utxo'
      TestBlock header txs <- pickBlind $ genBlockAt 1 [tx]
      monitor (label $ show transition)
      localChainState <-
        run $ newLocalChainState (initHistory ChainStateAt{spendableUTxO = utxo, recordedAt = Nothing})
      timeHandle <- pickBlind arbitrary
      let callback = \case
            Rollback{} -> failure "rolled back but expected roll forward."
            PostTxError{} -> failure "Unexpected PostTxError event"
            Tick{} -> pure ()
            Observation{observedTx} -> do
              case observedTx of
                OnInitTx{} -> transition `shouldBe` Transition.Init
                OnDepositTx{} -> transition `shouldBe` Transition.Deposit
                OnRecoverTx{} -> transition `shouldBe` Transition.Recover
                OnDecrementTx{} -> transition `shouldBe` Transition.Decrement
                OnIncrementTx{} -> transition `shouldBe` Transition.Increment
                OnCloseTx{} -> transition `shouldBe` Transition.Close
                OnContestTx{} -> transition `shouldBe` Transition.Contest
                OnPartialFanoutTx{} -> transition `shouldBe` Transition.PartialFanout
                -- FinalPartialFanout is observed as OnFanoutTx (same terminal effect)
                OnFanoutTx{} -> transition `shouldSatisfy` (`elem` [Transition.Fanout, Transition.FinalPartialFanout])

      let handler =
            chainSyncHandler
              nullTracer
              callback
              (const $ pure timeHandle)
              ctx
              localChainState
      run $ onRollForward handler header txs

    prop "ignores invalid transactions onRollForward" . monadicIO $ do
      -- NOTE: Generate a valid state transition, but then mark it as invalid.
      -- This is sufficient to simulate an where and adversary would create a
      -- transaction that looks like a proper transaction, but not entirely and
      -- scripts would fail, but deliberately marks the tx as invalid (only at
      -- the expense of collateral) to trick the hydra-node into thinking the
      -- state transition happened.
      (ctx, st, utxo', validTx, transition) <- pick genChainStateWithTx
      let tx = fromLedgerTx $ toLedgerTx validTx & isPhase2ValidTxL .~ Phase2Invalid
      let utxo = getKnownUTxO st <> utxo'

      TestBlock header txs <- pickBlind $ genBlockAt 1 [tx]
      monitor (label $ show transition)

      localChainState <-
        run $ newLocalChainState (initHistory ChainStateAt{spendableUTxO = utxo, recordedAt = Nothing})
      timeHandle <- pickBlind arbitrary
      let callback = \case
            Rollback{} -> failure "rolled back but expected roll forward."
            PostTxError{} -> failure "Unexpected PostTxError event"
            Tick{} -> pure ()
            Observation{observedTx} -> failure $ "Unexpected observation: " <> show observedTx

      let handler =
            chainSyncHandler
              nullTracer
              callback
              (const $ pure timeHandle)
              ctx
              localChainState
      run $ onRollForward handler header txs

    prop "traces an init minting head tokens but carrying an invalid period" . monadicIO $ do
      ctx <- pickBlind (genHydraContext maximumNumberOfParties)
      cctx <- pickBlind $ pickChainContext ctx
      seedInput <- pickBlind arbitrary
      let initTx = initialize cctx defaultPParams seedInput (ctxParticipants ctx) (ctxHeadParameters ctx)
          negativePeriod = OnChain.UnsafeContestationPeriod (-1000)
      headOut <- run . maybe (failure "init tx has no outputs") pure $ txOuts' initTx !!? 0
      let (tx, _) =
            applyMutation
              (ChangeOutput 0 $ modifyInlineDatum (replaceContestationPeriod negativePeriod) headOut)
              (initTx, mempty)
      TestBlock header txs <- pickBlind $ genBlockAt 1 [tx]
      timeHandle <- pickBlind arbitrary

      traces <- run $ newTVarIO []
      localChainState <- run $ newLocalChainState (initHistory initialChainState)
      let callback = \case
            Observation{observedTx} -> failure $ "Unexpected observation: " <> show observedTx
            _ -> pure ()
          handler =
            chainSyncHandler
              (traceInTVar traces "HandlersSpec")
              callback
              (const $ pure timeHandle)
              cctx
              localChainState
      run $ onRollForward handler header txs

      entries <- run $ readTVarIO traces
      let malformed = [(txId, notAnInitReason) | ObservedMalformedInitTx{txId, notAnInitReason} <- message <$> entries]
      pure $
        malformed
          === [ (getTxId (getTxBody tx), InvalidContestationPeriodInDatum "contestation period is not a positive whole number of seconds: -1000ms")
              ]

    prop "rollbacks state onRollBackward" . monadicIO $ do
      (chainContext, chainStateAt, blocks) <- pickBlind genSequenceOfObservableBlocks
      rollbackPoint <- pick $ genRollbackPoint blocks
      monitor $ label ("Rollback to: " <> show (chainSlotFromPoint rollbackPoint) <> " / " <> show (length blocks))
      timeHandle <- pickBlind arbitrary

      -- Stub for recording Rollback events
      rolledBackTo <- run $ newLabelledEmptyTMVarIO "rolled-back-to"
      let callback = \case
            Rollback{rolledBackChainState} ->
              atomically $ putTMVar rolledBackTo (initHistory rolledBackChainState)
            _ -> pure ()
      localChainState <- run $ newLocalChainState (initHistory chainStateAt)
      let handler =
            chainSyncHandler
              nullTracer
              callback
              (const $ pure timeHandle)
              chainContext
              localChainState

      -- Simulate some chain following
      run $ forM_ blocks $ \(TestBlock header txs) -> onRollForward handler header txs
      -- Inject the rollback to somewhere between any of the previous state
      result <- run $ try @_ @SomeException $ onRollBackward handler rollbackPoint
      monitor . counterexample $ "try onRollBackward: " <> show result
      assert $ isRight result

      mRolledBackChainStateHistory <- run . atomically $ tryReadTMVar rolledBackTo
      let mRolledBackChainState = fmap currentState mRolledBackChainStateHistory
      monitor . counterexample $ "rolledBackTo: " <> show mRolledBackChainState
      pure $ (chainStateSlot <$> mRolledBackChainState) === Just (chainSlotFromPoint rollbackPoint)

  describe "LocalChainState" $ do
    prop "can resume from chain state" . monadicIO $ do
      (chainContext, chainStateAt, blocks) <- pickBlind genSequenceOfObservableBlocks
      timeHandle <- pickBlind arbitrary

      -- Use the handler to evolve the chain state to some new, latest version
      localChainState <- run $ newLocalChainState (initHistory chainStateAt)
      let handler =
            chainSyncHandler
              nullTracer
              (\_ -> pure ())
              (const $ pure timeHandle)
              chainContext
              localChainState
      run $ forM_ blocks $ \(TestBlock header txs) -> onRollForward handler header txs
      latestChainState <- run . atomically $ getLatest localChainState
      assert $ latestChainState /= chainStateAt

      -- Provided the latest chain state the LocalChainState must be able to
      -- rollback and forward
      prevAdvancedChainState <- run . atomically $ history localChainState
      resumedLocalChainState <- run $ newLocalChainState prevAdvancedChainState
      let resumedHandler =
            chainSyncHandler
              nullTracer
              (\_ -> pure ())
              (const $ pure timeHandle)
              chainContext
              resumedLocalChainState

      (rollbackPoint, blocksAfter) <- pickBlind $ genRollbackBlocks blocks
      monitor $ label $ "Rollback " <> show (length blocksAfter) <> " blocks"

      run $ onRollBackward resumedHandler rollbackPoint
      -- NOTE: Sanity check that the rollback was affecting the local state
      rolledBackChainState <- run . atomically $ getLatest resumedLocalChainState
      assert $ null blocksAfter || rolledBackChainState /= latestChainState
      run $ forM_ blocksAfter $ \(TestBlock header txs) -> onRollForward resumedHandler header txs
      latestResumedChainState <- run . atomically $ getLatest resumedLocalChainState
      pure $ latestResumedChainState === latestChainState

  describe "UTxO splitting" $ do
    it "splits UTxO into n and remaining" $ do
      let utxo = generateWith (arbitrary `suchThat` \u -> UTxO.size u > 3) 42
          n = 2
          pairs = UTxO.toList utxo
          (first', rest) = (UTxO.fromList (take n pairs), UTxO.fromList (drop n pairs))
      UTxO.size (first' :: UTxO) `shouldBe` n
      UTxO.size rest `shouldBe` (UTxO.size utxo - n)

  describe "fitsTx" $ do
    -- Each test measures the real serialised byte size of a generated tx and
    -- compares it against a randomly chosen limit so that both outcomes (fits /
    -- does not fit) occur naturally rather than being hardcoded.  'cover'
    -- assertions verify that QuickCheck actually exercises both branches.

    prop "skips script evaluation and returns False when tx exceeds size limit" $
      forAll arbitrary $ \tx ->
        forAll (sizeLimit tx) $ \limit -> monadicIO $ do
          let txBytes :: Int
              txBytes = BS.length (serialiseToCBOR tx)
              sizeOk = txBytes <= limit
          let sizeCheck :: Tx -> IO Bool
              sizeCheck t = pure $ BS.length (serialiseToCBOR t) <= limit
              -- When size fails the short-circuit must prevent evalCosts from
              -- being called at all; the throw proves it.
              evalCosts :: Tx -> UTxO -> IO (Either EvaluationError EvaluationReport)
              evalCosts =
                if sizeOk
                  then \_ _ -> pure $ Right Map.empty
                  else \_ _ -> throwIO $ userError "evalCosts must not be called when size check fails"
          result <- run $ fitsTx nullTracer sizeCheck evalCosts mempty tx
          monitor $ counterexample $ "txBytes=" <> show txBytes <> ", limit=" <> show limit <> ", result=" <> show result
          monitor $ cover 40 sizeOk "size passes"
          monitor $ cover 40 (not sizeOk) "size fails"
          assert $ result == sizeOk

    prop "returns False when script evaluation returns a budget error" $
      forAll arbitrary $ \tx ->
        forAll (sizeLimit tx) $ \limit -> monadicIO $ do
          let txBytes :: Int
              txBytes = BS.length (serialiseToCBOR tx)
              sizeOk = txBytes <= limit
          let sizeCheck :: Tx -> IO Bool
              sizeCheck t = pure $ BS.length (serialiseToCBOR t) <= limit
              evalCosts :: Tx -> UTxO -> IO (Either EvaluationError EvaluationReport)
              evalCosts _ _ =
                pure $ Left $ TransactionBudgetOverspent (ExecutionUnits 100 100) (ExecutionUnits 50 50)
          result <- run $ fitsTx nullTracer sizeCheck evalCosts mempty tx
          monitor $ counterexample $ "txBytes=" <> show txBytes <> ", limit=" <> show limit <> ", result=" <> show result
          monitor $ cover 40 sizeOk "size passes"
          monitor $ cover 40 (not sizeOk) "size fails"
          -- Budget overrun is transient; always False regardless of size.
          assert $ not result

    prop "returns False when report contains a script execution failure" $
      forAll arbitrary $ \tx ->
        forAll (sizeLimit tx) $ \limit ->
          forAll genFailingReport $ \report -> monadicIO $ do
            let txBytes :: Int
                txBytes = BS.length (serialiseToCBOR tx)
                sizeOk = txBytes <= limit
            let sizeCheck :: Tx -> IO Bool
                sizeCheck t = pure $ BS.length (serialiseToCBOR t) <= limit
                evalCosts :: Tx -> UTxO -> IO (Either EvaluationError EvaluationReport)
                evalCosts _ _ = pure $ Right report
            result <- run $ fitsTx nullTracer sizeCheck evalCosts mempty tx
            monitor $ counterexample $ "txBytes=" <> show txBytes <> ", limit=" <> show limit <> ", report=" <> show report <> ", result=" <> show result
            monitor $ cover 40 sizeOk "size passes"
            monitor $ cover 40 (not sizeOk) "size fails"
            assert $ not result

    prop "returns True when size passes and all scripts succeed" $
      forAll arbitrary $ \tx ->
        forAll (sizeLimit tx) $ \limit -> monadicIO $ do
          let txBytes :: Int
              txBytes = BS.length (serialiseToCBOR tx)
              sizeOk = txBytes <= limit
          let sizeCheck :: Tx -> IO Bool
              sizeCheck t = pure $ BS.length (serialiseToCBOR t) <= limit
              evalCosts :: Tx -> UTxO -> IO (Either EvaluationError EvaluationReport)
              evalCosts _ _ = pure $ Right Map.empty
          result <- run $ fitsTx nullTracer sizeCheck evalCosts mempty tx
          monitor $ counterexample $ "txBytes=" <> show txBytes <> ", limit=" <> show limit <> ", result=" <> show result
          monitor $ cover 40 sizeOk "size passes"
          monitor $ cover 40 (not sizeOk) "size fails"
          -- Empty report means all scripts pass; result tracks whether size passed.
          assert $ result == sizeOk

    prop "result matches real Cardano protocol size limit and evaluateTx" $
      forAll arbitrary $ \tx -> monadicIO $ do
        let txBytes = BS.length (serialiseToCBOR tx)
            sizeOk = withinSizeLimits tx
            sizeCheck :: Tx -> IO Bool
            sizeCheck = pure . withinSizeLimits
            evalCosts :: Tx -> UTxO -> IO (Either EvaluationError EvaluationReport)
            evalCosts t u = pure $ evaluateTx t u
            evalResult = evaluateTx tx mempty
            evalOk = case evalResult of
              Right report -> all isRight (Map.elems report)
              Left _ -> False
        result <- run $ fitsTx nullTracer sizeCheck evalCosts mempty tx
        monitor $
          counterexample $
            "txBytes="
              <> show txBytes
              <> ", maxTxSize="
              <> show maxTxSize
              <> ", sizeOk="
              <> show sizeOk
              <> ", evalOk="
              <> show evalOk
              <> ", result="
              <> show result
        monitor $ cover 50 sizeOk "within real protocol size limit"
        assert $ result == (sizeOk && evalOk)

  describe "findLargestFitting" $ do
    it "returns Nothing when upper bound is 0" $ do
      result <- findLargestFitting (pure . Just :: Int -> IO (Maybe Int)) 0
      result `shouldBe` Nothing

    it "returns Nothing when tryTx never fits" $ do
      result <- findLargestFitting (const $ pure Nothing :: Int -> IO (Maybe Int)) 10
      result `shouldBe` Nothing

    it "returns the upper bound when tryTx always fits" $ do
      result <- findLargestFitting (pure . Just :: Int -> IO (Maybe Int)) 10
      result `shouldBe` Just 10

    prop "returns the largest n where tryTx fits" $
      \(Positive maxChunk) (NonNegative threshold) ->
        -- k is the threshold in [0..maxChunk]: fits for [1..k], fails for [k+1..maxChunk]
        let k = threshold `mod` (maxChunk + 1)
         in monadicIO $ do
              monitor $ counterexample $ "maxChunk=" <> show maxChunk <> ", k=" <> show k
              result <- run $ findLargestFitting (\n -> pure $ if n <= k then Just n else Nothing) maxChunk
              let expected = if k == 0 then Nothing else Just k
              monitor $ counterexample $ "expected=" <> show expected <> ", got=" <> show result
              assert $ result == expected

    prop "uses at most ceil(log2 n) + 1 evaluations" $
      \(Positive maxChunk) ->
        -- (,) (Sum Int) is a Monad via the base Monoid-writer instance; each
        -- tryTx call contributes Sum 1 so the fst accumulates the total.
        let (Sum count, _) =
              findLargestFitting
                (\n -> (Sum 1, Just n))
                maxChunk
            bound = (ceiling (logBase 2 (fromIntegral maxChunk :: Double) :: Double) :: Int) + 1
         in counterexample ("maxChunk=" <> show maxChunk <> ", evaluations=" <> show count <> ", bound=" <> show bound) $
              count <= bound

    prop "propagates exceptions thrown by tryTx" $
      \(Positive maxChunk) -> monadicIO $ do
        let tryTx :: Int -> IO (Maybe Int)
            tryTx _ = throwIO $ userError "structural failure"
        monitor $ counterexample $ "maxChunk=" <> show maxChunk
        run $
          findLargestFitting tryTx maxChunk
            `shouldThrow` \e -> ioeGetErrorString e == "structural failure"

    prop "take and drop split preserves all entries and sizes" $
      \(utxo :: UTxO) (NonNegative n) ->
        let pairs = UTxO.toList utxo
            (first', rest) = (UTxO.fromList (take n pairs), UTxO.fromList (drop n pairs))
            expectedFirst = min n (UTxO.size utxo)
            utxoSize = UTxO.size utxo
         in counterexample ("n=" <> show n <> ", utxoSize=" <> show utxoSize) $
              cover 20 (n < utxoSize && utxoSize > 0) "normal split" $
                cover 20 (n >= utxoSize && utxoSize > 0) "n exceeds UTxO size" $
                  cover 5 (utxoSize == 0) "empty UTxO" $
                    UTxO.size first' == expectedFirst
                      && UTxO.size rest == utxoSize - expectedFirst
                      && UTxO.toList (first' <> rest) == UTxO.toList (utxo :: UTxO)

  describe "posting across an era change" $ do
    prop "preserves Conway inputs and outputs through a Dijkstra round trip" $ \utxo ->
      compatibleUTxO (upgradeUTxO utxo) === utxo

    it "discards an Init balanced with stale parameters before submission" $ do
      let updated = defaultPParams & ppMaxTxSizeL .~ 12_345
      params <- newIORef defaultPParams
      balancedWith <- newIORef Nothing
      submittedWith <- newIORef []
      let wallet =
            permissiveWallet
              { getPParams = ConwayParameters <$> readIORef params <* writeIORef params updated
              , coverFee = \current _ tx -> inConway tx $ do
                  writeIORef balancedWith (Just current)
                  pure (Right tx)
              }
          submit _ = do
            seen <- readIORef balancedWith
            modifyIORef' submittedWith (seen :)
            pure Accepted
      (chain, request) <- initPostingChain wallet submit
      postTx chain request
      readIORef submittedWith `shouldReturn` [Just updated]

    it "rebuilds a Conway Init on Dijkstra if the fork happens before submission" $ do
      params <- newIORef (ConwayParameters defaultPParams)
      sent <- newIORef []
      let wallet = permissiveWallet{getPParams = readIORef params <* writeIORef params (DijkstraParameters emptyPParams)}
          submit signed = Accepted <$ modifyIORef' sent (postingEra signed :)
      (chain, request) <- initPostingChain wallet submit
      postTx chain request
      readIORef sent `shouldReturn` [Api.AnyCardanoEra Api.DijkstraEra]

    it "rebuilds after an explicit era rejection from the queue" $ do
      params <- newIORef (ConwayParameters defaultPParams)
      sent <- newIORef []
      let wallet = permissiveWallet{getPParams = readIORef params}
          submit signed = do
            modifyIORef' sent (postingEra signed :)
            case signed of
              ConwayTx tx -> do
                writeIORef params $ DijkstraParameters emptyPParams
                pure $ RebuildRequired $ FailedToPostTx "era mismatch" tx
              DijkstraTx{} -> pure Accepted
      (chain, request) <- initPostingChain wallet submit
      postTx chain request
      reverse <$> readIORef sent `shouldReturn` [Api.AnyCardanoEra Api.ConwayEra, Api.AnyCardanoEra Api.DijkstraEra]

    it "stops after one rebuild and never retries a signed API submission" $ do
      calls <- newIORef (0 :: Int)
      let err = UnexpectedPostTxError @Tx "rejected"
          submit _ = RebuildRequired err <$ modifyIORef' calls (+ 1)
      (chain, request) <- initPostingChain permissiveWallet submit
      postTx chain request `shouldThrow` (== err)
      readIORef calls `shouldReturn` 2
      signed <- generate arbitrary
      submitTx chain signed `shouldThrow` (== err)
      readIORef calls `shouldReturn` 3

    it "returns ordinary rejections without rebuilding or retrying" $ do
      calls <- newIORef (0 :: Int)
      signed <- generate arbitrary
      let err = FailedToPostTx "bad inputs" signed
          submit _ = Rejected err <$ modifyIORef' calls (+ 1)
      (chain, request) <- initPostingChain permissiveWallet submit
      postTx chain request `shouldThrow` (== err)
      readIORef calls `shouldReturn` 1
      submitTx chain signed `shouldThrow` (== err)
      readIORef calls `shouldReturn` 2

    it "does not resubmit when the result is unknown" $ do
      calls <- newIORef (0 :: Int)
      let submit _ = modifyIORef' calls (+ 1) >> throwIO (userError "connection lost")
      (chain, request) <- initPostingChain permissiveWallet submit
      postTx chain request `shouldThrow` \e -> ioeGetErrorString e == "connection lost"
      readIORef calls `shouldReturn` 1

    it "forwards signed Conway transactions without querying Blockfrost parameters" $ do
      ctx <- generate $ genHydraContextFor 1 >>= pickChainContext
      chainState <- newLocalChainState (initHistory initialChainState)
      tx <- generate arbitrary
      let wallet = permissiveWallet{getPParams = fail "Unexpected parameter query"}
          chain = mkChain nullTracer (pure incrementTimeHandle) wallet ctx dperiod chainState (conwaySubmission (`shouldBe` tx))
      submitTx chain tx

    it "preserves the witnesses and ID of a signed API transaction submitted on Dijkstra" $ do
      sk <- Api.generateSigningKey Api.AsPaymentKey
      let signed = Cardano.signTx sk $ fromLedgerTx @Api.ConwayEra $ L1.mkBasicTx L1.mkBasicTxBody
      calls <- newIORef (0 :: Int)
      let submit = \case
            ConwayTx{} -> failure "Expected Dijkstra"
            DijkstraTx tx -> do
              modifyIORef' calls (+ 1)
              fmap serialiseToCBOR (asConwayTx tx) `shouldBe` Right (serialiseToCBOR signed)
              Cardano.mkTxIn tx 0 `shouldBe` Cardano.mkTxIn signed 0
              pure Accepted
      submitSigned (Api.AnyCardanoEra Api.DijkstraEra) submit signed
      readIORef calls `shouldReturn` 1

    it "preserves the missing fuel error when posting on Dijkstra" $ do
      let wallet =
            permissiveWallet
              { getPParams = pure $ DijkstraParameters emptyPParams
              , coverFee = \_ _ _ -> pure $ Left ErrNoFuelUTxOFound
              }
      (chain, request) <- initPostingChain wallet (const $ failure "Unexpected submission")
      postTx chain request `shouldThrow` \(err :: PostTxError Tx) -> case err of
        NoFuelUTXOFound{} -> True
        _ -> False

    it "reports the Close template on wallet failure and its actual L1 ID on rejection" $ do
      (ctx, open, extra, tx, _) <- generate $ Transition.genCloseTx 1
      let inputs = getKnownUTxO ctx <> getKnownUTxO open <> extra
          finalize wallet = finalizeTxWith wallet inputs (DijkstraParameters emptyPParams) tx
          noFuel = permissiveWallet{coverFee = \_ _ _ -> pure $ Left ErrNoFuelUTxOFound}
      finalize noFuel `shouldThrow` (== NoFuelUTXOFound tx)
      DijkstraTx close <- finalize permissiveWallet
      asConwayTx close `shouldSatisfy` isLeft
      submissionError (DijkstraTx close) "rejected" `shouldBe` FailedToPostL1Tx "rejected" (l1TxId close)

    it "rejects a stale deposit draft and preserves required signers on a fresh Dijkstra draft" $ do
      (ctx, st@OpenState{headId}, inputs, _) <- generate $ genDepositTx 1
      cctx <- generate $ pickChainContext ctx
      chainState <- newLocalChainState (initHistory ChainStateAt{spendableUTxO = getKnownUTxO st, recordedAt = Nothing})
      params <- newIORef $ ConwayParameters pparamsWithMainnetValueLimit
      sk <- Api.generateSigningKey Api.AsPaymentKey
      required <- generate arbitrary
      stake <- generate arbitrary
      let wallet =
            permissiveWallet
              { sign = Cardano.signTx sk
              , getPParams = readIORef params
              , coverFee = \_ _ tx -> do
                  writeIORef params $ DijkstraParameters (emptyPParams & ppMaxTxSizeL .~ 16384 & L1.ppMaxValSizeL .~ 5000)
                  pure (Right tx)
              }
          chain = mkChain nullTracer (pure incrementTimeHandle) wallet cctx dperiod chainState (conwaySubmission $ const $ failure "Unexpected submission")
          deadline = DepositDeadline $ posixSecondsToUTCTime 5000000000
          funded = UTxO.fromList $ second (modifyTxOutValue (<> lovelaceToValue 20_000_000)) <$> UTxO.toList inputs
          blueprint@CommitBlueprintTx{blueprintTx} = mkSimpleBlueprintTx funded
          withSigners = toLedgerTx blueprintTx & bodyTxL . L1.reqSignerHashesTxBodyL .~ fromList [required]
          draft body = draftDepositTx chain headId defaultPParams InitialSnapshot{headId} blueprint{blueprintTx = fromLedgerTx body} deadline Nothing
      draft withSigners `shouldReturn` Left (FailedToConstructDepositTx "L1 parameters changed. Please draft the deposit again.")
      fresh <- draft withSigners >>= either (failure . show) pure
      observeDepositTx Fixture.testNetworkId fresh `shouldSatisfy` isJust
      toLedgerTx fresh ^. bodyTxL . L1.reqSignerHashesTxBodyL `shouldBe` fromList [required]
      let submit = \case
            ConwayTx{} -> failure "Expected Dijkstra"
            DijkstraTx tx -> Accepted <$ (asConwayTx tx `shouldBe` Right fresh)
      submitSigned (Api.AnyCardanoEra Api.DijkstraEra) submit fresh
      let unsupported = withSigners & bodyTxL . L1.certsTxBodyL .~ StrictSeq.singleton (L1.RegTxCert stake)
      draft unsupported >>= \case
        Left FailedToConstructDepositTx{} -> pure ()
        _ -> failure "Expected a deposit construction error for a legacy registration certificate"

  describe "findFittingFanoutTx" $ do
    it "reuses the last confirmed size, searches below a miss and remembers the smaller batch" $ do
      (ctx, ClosedState{seedTxIn, contestationDeadline}, spendableUTxO, deadlineSlot, outputs) <-
        generate $ genClosedStateForFanoutOfSize 3 50
      chainState <- newLocalChainState (initHistory ChainStateAt{spendableUTxO, recordedAt = Nothing})
      limit <- newIORef 5
      checks <- newIORef []
      submitted <- newIORef []
      let wallet =
            permissiveWallet
              { isTxWithinSizeLimits = \_ tx -> do
                  let n = chunkSizeOf tx
                  modifyIORef' checks (n :)
                  (n <=) <$> readIORef limit
              }
          timeHandle = mkTimeHandle deadlineSlot Fixture.systemStart eraHistoryWithoutHorizon
          submit tx = do
            modifyIORef' submitted (chunkSizeOf tx :)
            atomically $ pushNew chainState ChainStateAt{spendableUTxO = utxoFromTx tx, recordedAt = Nothing}
          chain = mkChain nullTracer (pure timeHandle) wallet ctx dperiod chainState (conwaySubmission submit)
          headSeed = txInToHeadSeed seedTxIn
          continue distributed newLimit = do
            writeIORef checks []
            writeIORef limit newLimit
            let utxoToDistribute = UTxO.fromList $ drop distributed $ UTxO.toList outputs
            postTx chain FinalPartialFanoutTx{utxoToDistribute, headSeed, contestationDeadline}
            reverse <$> readIORef checks
          start = postTx chain FanoutTx{utxo = outputs, utxoToCommit = Nothing, utxoToDecommit = Nothing, headSeed, contestationDeadline}
      start
      continue 5 8 `shouldReturn` [5]
      smaller <- continue 10 2
      take 1 smaller `shouldBe` [5]
      drop 1 smaller `shouldSatisfy` all (\n -> n > 0 && n < 5)
      continue 12 8 `shouldReturn` [2]
      -- Back at the original closed output, the last batch no longer applies.
      atomically $ pushNew chainState ChainStateAt{spendableUTxO, recordedAt = Nothing}
      start
      readIORef submitted `shouldReturn` [8, 2, 2, 5, 5]

    it "does not carry the last batch of a completed selection into the next request" $ do
      (ctx, ClosedState{seedTxIn, contestationDeadline}, spendableUTxO, deadlineSlot, outputs) <-
        generate $ genClosedStateForFanoutOfSize 3 12
      chainState <- newLocalChainState (initHistory ChainStateAt{spendableUTxO, recordedAt = Nothing})
      submitted <- newIORef []
      let timeHandle = mkTimeHandle deadlineSlot Fixture.systemStart eraHistoryWithoutHorizon
          submit tx = do
            modifyIORef' submitted (chunkSizeOf tx :)
            atomically $ pushNew chainState ChainStateAt{spendableUTxO = utxoFromTx tx, recordedAt = Nothing}
          chain = mkChain nullTracer (pure timeHandle) permissiveWallet ctx dperiod chainState (conwaySubmission submit)
          headSeed = txInToHeadSeed seedTxIn
          select count utxoForProof = do
            let utxoToDistribute = UTxO.fromList $ take count $ UTxO.toList utxoForProof
            postTx chain PartialFanoutTx{utxoToDistribute, utxoForProof, headSeed, contestationDeadline}
      select 1 outputs
      select 7 (UTxO.fromList $ drop 1 $ UTxO.toList outputs)
      readIORef submitted `shouldReturn` [7, 1]

    it "rechecks the preferred transaction when only the script budget changes" $ do
      (ctx, ClosedState{seedTxIn}, spendableUTxO, deadlineSlot, outputs) <-
        generate $ genClosedStateForFanoutOfSize 3 4
      preferredChecks <- newIORef []
      let preferred = unsafeFanout ctx spendableUTxO seedTxIn outputs Nothing Nothing deadlineSlot
          reducedBudget = ExecutionUnits 1 1
          reduced = defaultPParams & ppMaxTxExUnitsL .~ toLedgerExUnits reducedBudget
      params <- newIORef defaultPParams
      let wallet =
            permissiveWallet
              { getPParams = ConwayParameters <$> readIORef params <* writeIORef params reduced
              , evaluateScriptCosts = \current tx _ -> inConway tx $ do
                  when (tx == preferred) $ modifyIORef' preferredChecks (current :)
                  pure $
                    if current == reduced && tx == preferred
                      then Left $ TransactionBudgetOverspent (ExecutionUnits 2 2) reducedBudget
                      else Right Map.empty
              }
      (checked, _, selected) <- findFittingFanoutTx nullTracer wallet ctx spendableUTxO seedTxIn Nothing (RemainingUTxO (Just preferred)) outputs deadlineSlot
      reverse <$> readIORef preferredChecks `shouldReturn` [defaultPParams, reduced]
      checked `shouldBe` ConwayParameters reduced
      selected `shouldNotBe` preferred
      chunkSizeOf selected `shouldBe` 3

    -- Use one unit of size per distributed output so the largest fitting
    -- batch is known independently of serialization and the search algorithm.
    forM_
      [ ("shares one set of limits across candidates and refreshes before balancing", [5, 5, 5], Just 5)
      , ("discards the old winner when the limit shrinks", [5, 2, 2, 2], Just 2)
      , ("retries an empty search when the limit increases", [0, 4, 4, 4], Just 4)
      , ("does not submit the old winner when nothing fits anymore", [5, 0, 0], Nothing)
      , ("stops without submitting when the limits change twice", [5, 2, 3], Nothing)
      ]
      $ \(name, limits, expected) -> it name $ do
        (ctx, ClosedState{seedTxIn, contestationDeadline}, spendableUTxO, deadlineSlot, utxoForProof) <-
          generate $ genClosedStateForFanoutOfSize 3 8
        chainState <- newLocalChainState (initHistory ChainStateAt{spendableUTxO, recordedAt = Nothing})
        remaining <- newIORef limits
        current <- newIORef Nothing
        balanced <- newIORef []
        submitted <- newIORef []
        let wallet =
              permissiveWallet
                { getPParams = do
                    readIORef remaining >>= \case
                      [] -> fail "Unexpected protocol parameter query"
                      limit : rest -> do
                        writeIORef remaining rest
                        let params = defaultPParams & ppMaxTxSizeL .~ limit
                        writeIORef current (Just params)
                        pure $ ConwayParameters params
                , isTxWithinSizeLimits = \params tx -> inConway tx $ do
                    readIORef current `shouldReturn` Just params
                    pure $ fromIntegral (chunkSizeOf tx) <= params ^. ppMaxTxSizeL
                , evaluateScriptCosts = \params tx _ -> inConway tx $ do
                    readIORef current `shouldReturn` Just params
                    pure $ Right Map.empty
                , coverFee = \params _ tx -> inConway tx $ do
                    readIORef current `shouldReturn` Just params
                    modifyIORef' balanced (chunkSizeOf tx :)
                    pure $ Right tx
                }
            timeHandle = mkTimeHandle deadlineSlot Fixture.systemStart eraHistoryWithoutHorizon
            submit tx = modifyIORef' submitted (chunkSizeOf tx :)
            chain = mkChain nullTracer (pure timeHandle) wallet ctx dperiod chainState (conwaySubmission submit)
            headSeed = txInToHeadSeed seedTxIn
            utxoToDistribute = UTxO.fromList $ take 7 $ UTxO.toList utxoForProof
            post = postTx chain PartialFanoutTx{utxoToDistribute, utxoForProof, headSeed, contestationDeadline}
        case expected of
          Nothing -> post `shouldThrow` (== FailedToConstructPartialFanoutTx @Tx)
          Just _ -> post
        readIORef remaining `shouldReturn` []
        readIORef balanced `shouldReturn` maybeToList expected
        readIORef submitted `shouldReturn` maybeToList expected

    prop "throws StalePartialFanoutTx when on-chain accumulator doesn't match remaining UTxO" $
      forAll (genClosedStateForFanout 3) $
        \(cctx, ClosedState{seedTxIn}, spendableUTxO, deadlineSlot, _u0) ->
          monadicIO $ do
            -- A freshly generated UTxO won't match the commitment in the closed-head
            -- datum → partialFanout returns Left StaleChainState → StalePartialFanoutTx
            mismatchedUTxO <- run $ generate $ genUTxOAdaOnlyOfSize 5
            run $
              findFittingFanoutTx nullTracer permissiveWallet cctx spendableUTxO seedTxIn Nothing (RemainingUTxO Nothing) mismatchedUTxO deadlineSlot
                `shouldThrow` \(e :: PostTxError Tx) -> e == StalePartialFanoutTx

    prop "throws FailedToConstructPartialFanoutTx when no chunk size is in range" $
      forAll (genClosedStateForFanout 3) $
        \(cctx, ClosedState{seedTxIn}, spendableUTxO, deadlineSlot, _u0) ->
          monadicIO $ do
            -- A head with one UTxO left whose preferred tx did not fit: the
            -- search range is empty, so there is no chunk to post and the
            -- caller needs the terminal error to revert the head. Reporting
            -- 'StalePartialFanoutTx' instead - which the accumulator of this
            -- mismatched UTxO would produce - has HeadLogic ignore it, leaving
            -- the head wedged in FanoutProgress.
            mismatchedUTxO <- run $ generate $ genUTxOAdaOnlyOfSize 1
            run $
              findFittingFanoutTx nullTracer permissiveWallet cctx spendableUTxO seedTxIn Nothing (RemainingUTxO Nothing) mismatchedUTxO deadlineSlot
                `shouldThrow` \(e :: PostTxError Tx) -> e == FailedToConstructPartialFanoutTx

    prop "throws FailedToConstructPartialFanoutTx on non-stale structural failure" $
      forAll (genUTxOAdaOnlyOfSize 3) $ \fullUTxO -> monadicIO $ do
        ctx <- run $ generate arbitrary
        seedTxIn <- run $ generate genTxIn
        -- Empty spendableUTxO → CannotFindHeadOutput on every chunk size, which is
        -- a structural error (not a race condition) → FailedToConstructPartialFanoutTx
        run $
          findFittingFanoutTx nullTracer permissiveWallet ctx mempty seedTxIn Nothing (RemainingUTxO Nothing) fullUTxO 1
            `shouldThrow` \(e :: PostTxError Tx) -> e == FailedToConstructPartialFanoutTx

    prop "throws FailedToConstructPartialFanoutTx when no chunk fits within budget" $
      forAll (genClosedStateForFanout 3) $
        \(cctx, ClosedState{seedTxIn}, spendableUTxO, deadlineSlot, u0) ->
          monadicIO $ do
            -- Wallet always rejects on size → fits always returns False for every chunk
            -- → findLargestFitting returns Nothing → FailedToConstructPartialFanoutTx
            let wallet = permissiveWallet{isTxWithinSizeLimits = \_ _ -> pure False}
            run $
              findFittingFanoutTx nullTracer wallet cctx spendableUTxO seedTxIn Nothing (RemainingUTxO Nothing) u0 deadlineSlot
                `shouldThrow` \(e :: PostTxError Tx) -> e == FailedToConstructPartialFanoutTx

    prop "falls back to partial fanout when preferred tx doesn't fit" $
      forAll (genClosedStateForFanout 3) $
        \(cctx, ClosedState{seedTxIn}, spendableUTxO, deadlineSlot, u0) ->
          monadicIO $ do
            dummyTx <- run $ generate arbitrary
            -- First isTxWithinSizeLimits call (for the preferred tx) returns False;
            -- all subsequent calls (for binary-search partial-fanout candidates) return True.
            isFirst <- run $ newIORef True
            let wallet =
                  permissiveWallet
                    { isTxWithinSizeLimits = \_ _ -> do
                        first' <- readIORef isFirst
                        writeIORef isFirst False
                        pure (not first')
                    }
            -- Any exception thrown here will fail the test automatically.
            _ <- run $ findFittingFanoutTx nullTracer wallet cctx spendableUTxO seedTxIn Nothing (RemainingUTxO (Just dummyTx)) u0 deadlineSlot
            assert True

    -- These two run the real chunk search over large heads, so each case costs
    -- real Plutus evaluations. 'withMaxSuccess 1' keeps that to one draw while
    -- still reporting a replayable seed, which 'generate' inside an 'it' would
    -- not.
    prop "does not scale the number of candidate transactions with the head size" $
      withMaxSuccess 1 $
        forAllBlind (genClosedStateForFanoutOfSize 3 100) $ \small ->
          forAllBlind (genClosedStateForFanoutOfSize 3 400) $ \large ->
            monadicIO $ do
              (smallBuilds, smallTx) <- run $ searchForChunk small
              (largeBuilds, largeTx) <- run $ searchForChunk large
              let (smallChunk, largeChunk) = (chunkSizeOf smallTx, chunkSizeOf largeTx)
              monitor $
                counterexample $
                  "head of 100: "
                    <> show smallBuilds
                    <> " candidates built for a chunk of "
                    <> show smallChunk
                    <> "\nhead of 400: "
                    <> show largeBuilds
                    <> " candidates built for a chunk of "
                    <> show largeChunk
              -- No chunk can distribute more outputs than the deployed CRS
              -- verifies, so the range worth searching is fixed and the work
              -- spent finding the chunk must not grow with what is left in the
              -- head. Each candidate counted here is a transaction that was
              -- constructed, which rebuilds the head's accumulators, so the
              -- count is the cost.
              --
              -- A bound, not equality of the two counts: a binary search over
              -- the capped range takes one probe fewer when the answer happens
              -- to be a midpoint, and the two heads are drawn independently, so
              -- they can legitimately differ by one. That the chunk itself does
              -- not degenerate is pinned by "picks the largest chunk that fits".
              assert (smallBuilds <= maxChunkSearchBuilds && largeBuilds <= maxChunkSearchBuilds)

    prop "picks the largest chunk that fits" $
      withMaxSuccess 1 $
        forAllBlind (genClosedStateForFanoutOfSize 3 100) $
          \closedState@(cctx, ClosedState{seedTxIn}, spendableUTxO, deadlineSlot, u0) ->
            monadicIO $ do
              (_, tx) <- run $ searchForChunk closedState
              let chunk = chunkSizeOf tx
              monitor $ counterexample ("chunk chosen: " <> show chunk)
              monitor $ counterexample ("one more: " <> describeCandidate cctx spendableUTxO seedTxIn (chunk + 1) u0 deadlineSlot)
              -- The transaction the search hands back, not a rebuild of it: a
              -- rebuild re-runs the same code on the same inputs and cannot
              -- disagree, whereas this catches a search that returns a candidate
              -- other than the last one it accepted.
              chosenFits <- run $ fitsUnderRealLimits cctx spendableUTxO tx
              assert chosenFits
              -- What "largest" means, and the only genuinely independent half:
              -- one more output is built and checked, and must not fit. For an
              -- ada-only head the execution budget is what it runs into, well
              -- before the size limit or the CRS cap.
              -- A construction failure is not evidence that one more does not
              -- fit, it is a regression in its own right, so it fails the test
              -- rather than satisfying it.
              oneMore <-
                run $
                  case partialFanout cctx spendableUTxO seedTxIn (chunk + 1) u0 u0 deadlineSlot of
                    Left err -> pure (Left (show err :: Text))
                    Right candidate -> Right <$> fitsUnderRealLimits cctx spendableUTxO candidate
              case oneMore of
                Left err -> do
                  monitor $ counterexample ("one more could not be built at all: " <> toString err)
                  assert False
                Right oneMoreFits -> assert (not oneMoreFits)
              -- No chunk above the cap is ever attempted, whatever binds first.
              assert (chunk >= 1 && chunk <= deployedFanoutBatchSize)

  describe "canBeVerifiedOnChain" $
    -- The callers guard on this before building the whole-set transaction, so
    -- the fencepost decides whether a valid full fanout is attempted at all.
    it "accepts exactly up to the deployed CRS batch size" $ do
      canBeVerifiedOnChain (deployedFanoutBatchSize - 1) `shouldBe` True
      canBeVerifiedOnChain deployedFanoutBatchSize `shouldBe` True
      canBeVerifiedOnChain (deployedFanoutBatchSize + 1) `shouldBe` False

  describe "rejectOversizedDeposit" $ do
    prop "rejects deposit whose merged head value exceeds max value size" $
      -- 130 outputs, each with a token under a distinct policy id, accumulate
      -- to a merged head-output value of well over 5 kB serialized — beyond
      -- mainnet's 5000 byte maxValSize — so the increment transaction claiming
      -- the deposit would fail the ledger's OutputTooBigUTxO check.
      forAll (genDepositTxWith (genUTxOWithUniquePolicyTokensOfSize 130) 3) $
        \(ctx, st@OpenState{headId}, _, txDeposit) ->
          forAllBlind (pickChainContext ctx) $ \cctx ->
            case rejectOversizedDeposit pparamsWithMainnetValueLimit cctx (getKnownUTxO st) headId InitialSnapshot{headId} txDeposit (SlotNo 100) of
              Left DepositTooLarge{estimatedValueSize, maximumValueSize} ->
                property (estimatedValueSize > maximumValueSize)
              other ->
                counterexample ("expected DepositTooLarge, got: " <> show other) (property False)

    prop "rejects deposit whose increment tx would exceed max tx size" $
      -- With mainnet parameters this limit is unreachable: a worst-case
      -- increment is ~10.5 kB (deposit script 1615 B + parties-scaled datum
      -- and signatures ~3 kB + merged value bounded by maxValSize at 5 kB +
      -- skeleton), well below 16384 B. An artificially low max tx size
      -- exercises the guard for networks with smaller limits.
      forAll (genDepositTx 3) $
        \(ctx, st@OpenState{headId}, _, txDeposit) ->
          forAllBlind (pickChainContext ctx) $ \cctx ->
            case rejectOversizedDeposit (pparamsWithMainnetValueLimit & ppMaxTxSizeL .~ 1000) cctx (getKnownUTxO st) headId InitialSnapshot{headId} txDeposit (SlotNo 100) of
              Left DepositTooLarge{estimatedTxSize, maximumTxSize} ->
                property (estimatedTxSize > maximumTxSize)
              other ->
                counterexample ("expected DepositTooLarge, got: " <> show other) (property False)

    prop "accepts deposit whose increment tx fits within layer 1 limits" $
      forAll (genDepositTxWith (genUTxOAdaOnlyOfSize 5) 3) $
        \(ctx, st@OpenState{headId}, _, txDeposit) ->
          forAllBlind (pickChainContext ctx) $ \cctx ->
            rejectOversizedDeposit pparamsWithMainnetValueLimit cctx (getKnownUTxO st) headId InitialSnapshot{headId} txDeposit (SlotNo 100) === Right ()

    -- Reproduces #2871. A deposited output carrying a token at exactly its own
    -- minimum ADA passes 'rejectLowDeposits', but the deposit output built from
    -- it needs more ADA, because it embeds that output in its datum. The wallet
    -- then tops the deposit output up to min ADA while the datum keeps the
    -- original value, and 'observeDepositTx' refuses the tx the node drafted.
    prop "accepted deposits stay observable after coverFee tops up min ADA" $
      forAll (genUTxOWithUniquePolicyTokensOfSize 1) $ \tokenUTxO ->
        forAll (mkHeadId <$> arbitrary) $ \headId ->
          forAll arbitrary $ \deadline ->
            forAllBlind (genUTxOAdaOnlyOfSize 1) $ \feeUTxO ->
              let
                -- Put the deposited output in the danger band: enough ADA for
                -- itself, not enough for the deposit output that wraps it.
                atOwnMinimum :: TxOut CtxUTxO -> TxOut CtxUTxO
                atOwnMinimum o =
                  let minLovelace = calculateMinimumUTxO shelleyBasedEra Fixture.pparams (fromCtxUTxOTxOut o)
                   in modifyTxOutValue (\v -> v <> negateValue (lovelaceToValue (selectLovelace v)) <> lovelaceToValue minLovelace) o
                utxo = UTxO.fromList $ second atOwnMinimum <$> UTxO.toList tokenUTxO
                -- A wallet UTxO rich enough to pay the fee and the top-up.
                walletUTxO = UTxO.fromList $ second (modifyTxOutValue (<> lovelaceToValue 20_000_000)) <$> UTxO.toList feeUTxO
                toLedgerMap = Ledger.unUTxO . UTxO.toShelleyUTxO shelleyBasedEra
                drafted = depositTx Fixture.testNetworkId Fixture.pparams headId (mkSimpleBlueprintTx utxo) (SlotNo 1) deadline Nothing
               in
                case coverFee_ Fixture.pparams Fixture.systemStart Fixture.epochInfo (toLedgerMap utxo) (toLedgerMap walletUTxO) (toLedgerTx drafted) of
                  Left err -> property False & counterexample ("coverFee failed: " <> show err)
                  Right finalized ->
                    case rejectUnobservableDeposit Fixture.testNetworkId (fromLedgerTx finalized) of
                      Left DepositTooLow{providedValue, minimumValue} ->
                        let outstanding = minimumValue - providedValue
                            toppedUp = UTxO.fromList $ second (modifyTxOutValue (<> lovelaceToValue outstanding)) <$> UTxO.toList utxo
                            drafted' = depositTx Fixture.testNetworkId Fixture.pparams headId (mkSimpleBlueprintTx toppedUp) (SlotNo 1) deadline Nothing
                         in case coverFee_ Fixture.pparams Fixture.systemStart Fixture.epochInfo (toLedgerMap toppedUp) (toLedgerMap walletUTxO) (toLedgerTx drafted') of
                              Left err -> property False & counterexample ("coverFee (topped up) failed: " <> show err)
                              Right finalized' ->
                                conjoin
                                  [ providedValue === UTxO.totalLovelace utxo
                                  , outstanding > 0 & counterexample "outstanding amount should be positive"
                                  , isJust (observeDepositTx Fixture.testNetworkId (fromLedgerTx finalized')) & counterexample "topped-up deposit not observable"
                                  , isRight (rejectUnobservableDeposit Fixture.testNetworkId (fromLedgerTx finalized')) & counterexample "topped-up deposit still rejected"
                                  ]
                      other -> property False & counterexample ("expected DepositTooLow, got: " <> show other)

-- | Generate a byte-count limit that straddles the real serialised size of
-- @tx@, giving roughly equal probability of the size check passing or failing.
sizeLimit :: Tx -> Gen Int
sizeLimit tx = choose (0, BS.length (serialiseToCBOR tx) * 2)

-- | Generate an 'EvaluationReport' that contains at least one script failure
-- at an arbitrary witness index, optionally mixed with passing entries.
genFailingReport :: Gen EvaluationReport
genFailingReport = do
  failIdx <- ScriptWitnessIndexTxIn <$> arbitrary
  passingIdxs <- listOf (ScriptWitnessIndexTxIn <$> arbitrary)
  let passing = Map.fromList [(i, Right (ExecutionUnits 100 100)) | i <- passingIdxs]
  pure $ Map.insert failIdx (Left ScriptErrorExecutionUnitsOverflow) passing

-- | Create a chain sync handler which records events as they are called back.
recordEventsHandler :: ChainContext -> ChainStateAt -> (SlotNo -> GetTimeHandle IO) -> IO (ChainSyncHandler IO, IO [ChainEvent Tx])
recordEventsHandler ctx cs getTimeHandle = do
  eventsVar <- newLabelledTVarIO "events-recorded" []
  localChainState <- newLocalChainState (initHistory cs)
  let handler = chainSyncHandler nullTracer (recordEvents eventsVar) getTimeHandle ctx localChainState
  pure (handler, getEvents eventsVar)
 where
  getEvents :: TVar IO [ChainEvent Tx] -> IO [ChainEvent Tx]
  getEvents = readTVarIO

  recordEvents :: TVar IO [ChainEvent Tx] -> ChainEvent Tx -> IO ()
  recordEvents var event = do
    atomically $ modifyTVar var (event :)

-- | Whether a transaction is within the protocol's maximum transaction size,
-- measured the same way the real wallet measures it: 'Hydra.Chain.Direct.Wallet'
-- accepts a transaction of exactly the maximum size, so this is @<=@, not @<@.
withinSizeLimits :: Tx -> Bool
withinSizeLimits tx =
  fromIntegral (BS.length (serialiseToCBOR tx)) <= maxTxSize

-- | Number of outputs a fanout transaction distributes. Output 0 is the
-- continuing head output; the rest are the chunk.
chunkSizeOf :: Api.Tx era -> Int
chunkSizeOf tx = length (txOuts' tx) - 1

-- | A wallet that answers 'findFittingFanoutTx' truthfully - real script
-- evaluation, real size limit - while counting the candidate transactions it is
-- asked about.
--
-- The count is exact: 'fitsTx' calls 'isTxWithinSizeLimits' once per
-- constructed candidate before anything else, so one increment is one candidate
-- built. Building a candidate rebuilds the head's accumulators, which is what
-- makes the count worth bounding.
countingWallet :: IORef Int -> TinyWallet IO
countingWallet counter =
  permissiveWallet
    { evaluateScriptCosts = \_ tx utxo -> inConway tx $ pure (evaluateTx tx utxo)
    , isTxWithinSizeLimits = \_ tx -> do
        modifyIORef' counter (+ 1)
        inConway tx $ pure (withinSizeLimits tx)
    }

-- | Run the chunk search against a closed head, returning how many candidate
-- transactions were built and the one the search settled on.
searchForChunk :: (ChainContext, ClosedState, UTxO, SlotNo, UTxO) -> IO (Int, Tx)
searchForChunk (cctx, ClosedState{seedTxIn}, spendableUTxO, deadlineSlot, u0) = do
  counter <- newIORef 0
  (_, _, tx) <-
    findFittingFanoutTx
      nullTracer
      (countingWallet counter)
      cctx
      spendableUTxO
      seedTxIn
      Nothing
      SelectedUTxO{utxoForProof = u0}
      u0
      deadlineSlot
  (,tx) <$> readIORef counter

-- | Whether a transaction passes the size limit and script execution budget the
-- chunk search is held to.
fitsUnderRealLimits :: ChainContext -> UTxO -> Tx -> IO Bool
fitsUnderRealLimits cctx spendableUTxO =
  fitsTx
    nullTracer
    (pure . withinSizeLimits)
    (\t u -> pure (evaluateTx t u))
    (spendableUTxO <> getKnownUTxO cctx)

-- | Most candidates a capped binary search can build: the range is
-- @[1..deployedFanoutBatchSize]@ and each probe halves it, so this counts the
-- halvings. Notably it does not depend on the head size.
maxChunkSearchBuilds :: Int
maxChunkSearchBuilds = length (takeWhile (<= deployedFanoutBatchSize) (iterate (* 2) 1))

-- | Why a chunk of the given size is or is not a usable fanout candidate,
-- naming the limit it runs into. Only ever rendered into a counterexample.
describeCandidate :: ChainContext -> UTxO -> TxIn -> Int -> UTxO -> SlotNo -> String
describeCandidate cctx spendableUTxO seedTxIn n u0 deadlineSlot
  | n > deployedFanoutBatchSize = "chunk of " <> show n <> " is above the CRS cap"
  | otherwise =
      case partialFanout cctx spendableUTxO seedTxIn n u0 u0 deadlineSlot of
        Left err -> "chunk of " <> show n <> " could not be built: " <> show err
        Right candidate ->
          "chunk of "
            <> show n
            <> ": "
            <> show (BS.length (serialiseToCBOR candidate))
            <> " bytes of "
            <> show maxTxSize
            <> ", script evaluation "
            <> (if evaluates candidate then "succeeded" else "failed")
 where
  evaluates candidate =
    case evaluateTx candidate (spendableUTxO <> getKnownUTxO cctx) of
      Right report -> all isRight (Map.elems report)
      Left _ -> False

-- | A wallet that accepts every transaction, for tests that only care about
-- which error the chunk search reports.
permissiveWallet :: TinyWallet IO
permissiveWallet =
  TinyWallet
    { getUTxO = pure mempty
    , getSeedInput = pure Nothing
    , sign = id
    , coverFee = \_ _ tx -> pure (Right tx)
    , evaluateScriptCosts = \_ _ _ -> pure $ Right Map.empty
    , isTxWithinSizeLimits = \_ _ -> pure True
    , getPParams = pure $ ConwayParameters defaultPParams
    , reset = pure ()
    , update = \_ _ -> pure ()
    }

-- | A block used for testing. This is a simpler version of the cardano-api
-- 'Block' and can be de-/constructed easily.
data TestBlock = TestBlock BlockHeader [Tx]

-- | Thin wrapper which generates a 'TestBlock' at some specific slot.
genBlockAt :: SlotNo -> [Tx] -> Gen TestBlock
genBlockAt sl txs = do
  header <- adjustSlot <$> hedgehog genBlockHeader
  pure $ TestBlock header txs
 where
  adjustSlot (BlockHeader _ hash blockNo) =
    BlockHeader sl hash blockNo

-- | Pick a block point in a list of blocks.
genRollbackPoint :: [TestBlock] -> Gen ChainPoint
genRollbackPoint blocks =
  oneof
    [ pickFromBlocks
    , pure ChainPointAtGenesis
    ]
 where
  pickFromBlocks = do
    TestBlock header _ <- elements blocks
    pure $ getChainPoint header

-- | Pick a rollback point from a list of blocks and also yield the tail of
-- blocks to be replayed.
genRollbackBlocks :: [TestBlock] -> Gen (ChainPoint, [TestBlock])
genRollbackBlocks blocks =
  oneof
    [ pickFromBlocks
    , rollbackFromGenesis
    ]
 where
  rollbackFromGenesis =
    pure (ChainPointAtGenesis, blocks)

  pickFromBlocks = do
    toReplay <- elements $ tails blocks
    case toReplay of
      [] -> rollbackFromGenesis
      ((TestBlock header _) : blocksAfter) ->
        pure (getChainPoint header, blocksAfter)

-- | Generate a non-sparse sequence of blocks each containing an observable
-- transaction, starting from the returned on-chain head state.
--
-- Note that this does not generate the entire spectrum of observable
-- transactions in Hydra, but only init and deposits, which is already sufficient
-- to observe at least one state transition and different levels of rollback.
genSequenceOfObservableBlocks :: Gen (ChainContext, ChainStateAt, [TestBlock])
genSequenceOfObservableBlocks = do
  ctx <- genHydraContext maximumNumberOfParties
  let networkId = ctxNetworkId ctx
  -- NOTE: deposits must be generated from each participant POV, and thus, we
  -- need all their respective ChainContext to move on.
  -- XXX: This is not as important anymore with deposits
  allContexts <- deriveChainContexts ctx
  -- Pick a peer context which will perform the init
  cctx <- elements allContexts
  blks <- flip execStateT [] $ do
    txInit <- stepInit cctx (ctxParticipants ctx) (ctxHeadParameters ctx)
    let InitObservation{headId} = either (error . show) id $ observeInitTx txInit
    replicateM_ (length allContexts) $
      stepDeposit networkId headId
  pure (cctx, initialChainState, reverse blks)
 where
  nextSlot = do
    get <&> \case
      [] -> 1
      block : _ -> 1 + blockSlotNo block

  blockSlotNo (TestBlock (BlockHeader slotNo _ _) _) = slotNo

  putNextBlock tx = do
    sl <- nextSlot
    blk <- lift $ genBlockAt sl [tx]
    modify' (blk :)

  stepInit ctx participants params = do
    seedTxIn <- lift genTxIn
    let tx = initialize ctx defaultPParams seedTxIn participants params
    tx <$ putNextBlock tx

  stepDeposit networkId headId = do
    utxoToDeposit <- lift $ genUTxOAdaOnlyOfSize 1 `suchThat` (not . UTxO.null)
    slot <- nextSlot
    slotsUntilDeadline <- lift $ chooseEnum (0, 86400)
    let deadline =
          slotNoToUTCTime
            Fixture.systemStart
            Fixture.slotLength
            (slot + slotsUntilDeadline)
    let tx =
          depositTx
            networkId
            Fixture.pparams
            headId
            (mkSimpleBlueprintTx utxoToDeposit)
            slot
            deadline
            Nothing
    putNextBlock tx

-- | A one-second-slot chain at time 1000, matching the script evaluator's clock.
incrementTimeHandle :: TimeHandle
incrementTimeHandle = mkTimeHandle 1000 Fixture.systemStart eraHistoryWithoutHorizon

genIncrementToPost :: ContestationPeriod -> UTCTime -> Gen (ChainContext, UTxO, PostChainTx Tx, HeadId)
genIncrementToPost contestationPeriod deadline = do
  (ctx, OpenState{seedTxIn, headId}, deposit, spendableUTxO, _, snapshot) <-
    genIncrementTxWithSnapshot $ do
      ctx <- genHydraContextFor 1
      let configured = ctx{ctxContestationPeriod = contestationPeriod, ctxDepositPeriod = 120}
      (_, st@OpenState{headId}) <- genStOpen configured
      deposited <- genUTxOAdaOnlyOfSize 1
      let tx = depositTx (ctxNetworkId configured) Fixture.pparams headId (mkSimpleBlueprintTx deposited) 900 deadline Nothing
      pure (configured, st, deposited, tx)
  cctx <- pickChainContext ctx
  pure
    ( cctx
    , spendableUTxO
    , IncrementTx
        { headSeed = txInToHeadSeed seedTxIn
        , headId
        , headParameters = ctxHeadParameters ctx
        , incrementingSnapshot = snapshot
        , depositTxId = getTxId $ getTxBody deposit
        }
    , headId
    )

-- | Like 'genContestToPost', with the deadline as a slot of 'incrementTimeHandle'.
generateContestToPost :: IO (ChainContext, UTxO, PostChainTx Tx, SlotNo)
generateContestToPost = do
  (cctx, spendableUTxO, post, deadline) <- generate genContestToPost
  deadlineSlot <- either (failure . show) pure $ slotFromUTCTime incrementTimeHandle deadline
  pure (cctx, spendableUTxO, post, deadlineSlot)

-- | A closed head with a contestation period of 300 seconds and a newer snapshot to contest with.
genContestToPost :: Gen (ChainContext, UTxO, PostChainTx Tx, UTCTime)
genContestToPost = do
  ctx <- genHydraContextFor 1
  let configured = ctx{ctxContestationPeriod = 300}
      cp = ctxContestationPeriod configured
      version = 1
  (u0, stOpen@OpenState{headId}) <- genStOpen configured
  let (confirmedUTxO, utxoToDecommit) = splitUTxO u0
  closing <- genConfirmedSnapshot headId version 1 confirmedUTxO Nothing Nothing (Just utxoToDecommit) []
  cctx <- pickChainContext configured
  (startSlot, closePointInTime) <- genValidityBoundsFromContestationPeriod cp
  let txClose = unsafeClose cctx (getKnownUTxO stOpen) headId (ctxHeadParameters configured) version closing startSlot closePointInTime
      stClosed@ClosedState{contestationDeadline} = snd . fromJust $ observeClose stOpen txClose
  contesting <- genConfirmedSnapshot headId version (succ . number $ getSnapshot closing) confirmedUTxO Nothing Nothing (Just utxoToDecommit) (ctxHydraSigningKeys configured)
  pure
    ( cctx
    , getKnownUTxO stClosed
    , ContestTx{headId, headParameters = ctxHeadParameters configured, openVersion = version, contestingSnapshot = contesting}
    , contestationDeadline
    )

-- | A devnet clock at time 1000 with 0.1-second slots.
subsecondIncrementTimeHandle :: TimeHandle
subsecondIncrementTimeHandle =
  mkTimeHandle 10000 Fixture.systemStart $
    EraHistory . mkInterpreter . Summary . NonEmptyOne $
      EraSummary
        { eraStart = initBound
        , eraEnd = EraUnbounded
        , eraParams =
            EraParams
              { eraEpochSize = EpochSize 1
              , eraSlotLength = mkSlotLength 0.1
              , eraSafeZone = UnsafeIndefiniteSafeZone
              , eraGenesisWin = GenesisWindow 1
              , eraPerasRoundLength = NoPerasEnabled
              }
        }

shouldEvaluateScripts :: Either EvaluationError EvaluationReport -> Expectation
shouldEvaluateScripts = \case
  Left err -> expectationFailure $ show err
  Right report -> Map.elems report `shouldSatisfy` all isRight

-- | Conway-specific test wallets also check that posting selected Conway.
inConway :: Api.Tx era -> (era ~ Api.ConwayEra => IO a) -> IO a
inConway (Api.ShelleyTx Api.ShelleyBasedEraConway _) action = action
inConway _ _ = failure "Expected a Conway transaction"

initPostingChain :: TinyWallet IO -> (L1Tx -> IO SubmissionResult) -> IO (Chain Tx IO, PostChainTx Tx)
initPostingChain wallet submit = do
  ctx <- generate $ genHydraContextFor 1
  cctx <- generate $ pickChainContext ctx
  seed <- generate arbitrary
  chainState <- newLocalChainState (initHistory initialChainState)
  let submission =
        Submission
          { submitUserTx = submitSigned (Api.AnyCardanoEra Api.ConwayEra) submit
          , submitNodeTx = submit
          }
      chain = mkChain nullTracer (pure incrementTimeHandle) wallet{getSeedInput = pure $ Just seed} cctx dperiod chainState submission
  pure (chain, InitTx (ctxParticipants ctx) (ctxHeadParameters ctx))

postingEra :: L1Tx -> Api.AnyCardanoEra
postingEra = \case
  ConwayTx{} -> Api.AnyCardanoEra Api.ConwayEra
  DijkstraTx{} -> Api.AnyCardanoEra Api.DijkstraEra
