{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Hydra.HeadLogic.LifecycleSpec (spec) where

import Hydra.Prelude
import Test.Hydra.Prelude (Expectation, Spec, arbitrary, describe, generateWith, it, shouldBe)

import Cardano.Binary (decodeFull', serialize')
import Control.Monad (foldM)
import Crem.Inspect (inspectStates)
import Crem.StateMachine qualified as Crem
import Data.List qualified as List
import Hydra.API.ClientInput qualified as Client
import Hydra.Chain (ChainEvent (PostTxError, Tick), OnChainTx (OnContestTx, OnInitTx, OnPartialFanoutTx), PostChainTx (FinalPartialFanoutTx, InitTx, PartialFanoutTx, utxoForProof, utxoToDistribute), PostTxError (FailedToConstructFanoutTx, FailedToConstructPartialFanoutTx))
import Hydra.HeadLogic.Input qualified as Input
import Hydra.HeadLogic.Outcome (Effect (OnChainEffect), Outcome (Continue), StateChanged (..))
import Hydra.HeadLogic.State (ClosedState (..), FanoutMode (..), FinalizedState (..), HeadState (..), OnChainFanoutDatum (..), OpenState (..), PartialFanoutState (..), headIdOf)
import Hydra.HeadLogic.State.Head qualified as Head
import Hydra.HeadLogic.State.Node qualified as Machine
import Hydra.HeadLogic.State.Types (DepositOutput (..))
import Hydra.HeadLogicSpec (inClosedState', inIdleState, inOpenState, observeTx, testSnapshot)
import Hydra.Ledger.Simple (SimpleChainState (..), SimpleTx, simpleLedger)
import Hydra.Node.Environment (Environment (..))
import Hydra.Node.HeadLogic (Input (ClientInput), aggregateState, update)
import Hydra.Node.State (ChainPointTime (..), NodeState (..), SyncedStatus (..), initialChainTime, syncedStatus)
import Hydra.Tx (UTxOType)
import Hydra.Tx.Crypto (aggregate, sign)
import Hydra.Tx.HeadId (HeadId (UnsafeHeadId))
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.Snapshot (ConfirmedSnapshot (ConfirmedSnapshot), Snapshot)
import Test.Hydra.Ledger.Simple (utxoRef, utxoRefs)
import Test.Hydra.Node.Fixture (testEnvironment)
import Test.Hydra.Tx.Fixture (alice, aliceSk, testHeadId)

spec :: Spec
spec = describe "head lifecycle" $ do
  forM_ [("Open", "Open", opened), ("Closed", "Closed", closed), ("Closed with pending fanout", "Closed", pending), ("PartialFanout", "PartialFanout", partial), ("Finalized", "Finalized", finalized)] $ \(name, expected, before) ->
    it ("does not reopen or reset " <> name <> " from a retained HeadOpened") $ do
      let after = Machine.apply before openEvent
      after `shouldBe` before
      checkSteps before [(openEvent, expected)]

  forM_ [("automatic", initiated), ("selective", selected)] $ \(name, intent) -> do
    it ("cancels a failed " <> name <> " request before any distribution is observed") $ do
      checkSteps closed [(intent, "Closed"), (reverted, "Closed")]
      let cancelled = Machine.applyEvents closed [intent, reverted]
      case cancelled.headState of
        Closed{} -> cancelled `shouldBe` closed
        _ -> fail "expected a closed head after cancelling pending fanout"

    it ("records partial distribution after a pending " <> name <> " request") $
      checkSteps closed [(intent, "Closed"), (observed AwaitingSelection, "PartialFanout"), (finished, "Finalized")]

  forM_ [("automatic", Client.Fanout), ("selective", Client.PartialFanout $ utxoRef 1)] $ \(name, command) -> do
    it ("accepts a contest and adopts its snapshot during pending " <> name <> " fanout") $ do
      let before = closedWithCandidate False
          requested = applyInput before $ ClientInput command
          signatures = aggregate [sign aliceSk candidate]
          deadline = addUTCTime 1200 initialChainTime
          contested = applyInput requested $ observeTx $ OnContestTx testHeadId 2 deadline signatures
      case contested.headState of
        Closed st -> do
          st.confirmedSnapshot `shouldBe` ConfirmedSnapshot candidate signatures
          st.unconfirmedSnapshot `shouldBe` Nothing
          st.contestationDeadline `shouldBe` deadline
        _ -> fail "a contest cancels stale local fanout work while the Head remains Closed"
      restored <- either (fail . show) pure $ decodeFull' $ serialize' requested
      applyInput restored (observeTx $ OnContestTx testHeadId 2 deadline signatures) `shouldBe` contested

    it ("ignores a pre-contest failure after a new " <> name <> " fanout request") $ do
      let before = closedWithCandidate False
          oldRequest = update testEnvironment simpleLedger initialChainTime before $ ClientInput command
          pendingFirst = aggregateState before oldRequest
          signatures = aggregate [sign aliceSk candidate]
          contested = applyInput pendingFirst $ observeTx $ OnContestTx testHeadId 2 (addUTCTime 1200 initialChainTime) signatures
          newRequest = update testEnvironment simpleLedger initialChainTime contested $ ClientInput command
          pendingSecond = aggregateState contested newRequest
      case (oldRequest, newRequest) of
        (Continue _ [OnChainEffect oldTx], Continue _ [OnChainEffect _]) ->
          applyInput pendingSecond (Input.ChainInput $ PostTxError oldTx FailedToConstructFanoutTx Nothing) `shouldBe` pendingSecond
        _ -> fail "expected fanout requests before and after the contest"

    forM_ [False, True] $ \ready ->
      it ("preserves the candidate and readiness after a failed " <> name <> " fanout, ready=" <> show ready) $ do
        let before = closedWithCandidate ready
            outcome = update testEnvironment simpleLedger initialChainTime before $ ClientInput command
            requested = aggregateState before outcome
        case outcome of
          Continue _ [OnChainEffect tx] -> do
            restored <- either (fail . show) pure $ decodeFull' $ serialize' requested
            let cancelled = applyInput restored $ Input.ChainInput $ PostTxError tx FailedToConstructFanoutTx Nothing
            cancelled `shouldBe` before
            let tick = Input.ChainInput $ Tick (addUTCTime 601 initialChainTime) 1
                notified = applyInput cancelled tick
            case notified.headState of
              Closed st -> st.readyToFanoutSent `shouldBe` True
              _ -> fail "expected Closed after the deadline tick"
          _ -> fail $ "expected a pending fanout transaction, got " <> show outcome

    it ("notifies readiness while " <> name <> " fanout is pending") $ do
      let before = applyInput (closedWithCandidate False) $ ClientInput command
          outcome = update testEnvironment simpleLedger initialChainTime before $ Input.ChainInput $ Tick (addUTCTime 601 initialChainTime) 1
          after = aggregateState before outcome
          cancelled = Machine.apply after reverted
      case outcome of
        Continue changes _ -> filter (\case HeadIsReadyToFanout{} -> True; _ -> False) changes `shouldBe` [HeadIsReadyToFanout testHeadId]
        _ -> fail "expected a readiness notification while pending"
      case cancelled.headState of
        Closed st -> st.readyToFanoutSent `shouldBe` True
        _ -> fail "expected Closed after cancelling the request"

  it "observes another party's partial fanout without a local request" $ do
    checkSteps closed [(observed AwaitingSelection, "PartialFanout"), (finished, "Finalized")]
    checkProgress partial (utxoRef 1) (utxoRefs [2, 3]) AwaitingSelection

  forM_ [("observer", closed, AwaitingSelection), ("pending request", pending, AutoDrain)] $ \(name, initial, expectedMode) ->
    forM_ [("the whole remainder", utxoRefs [1, 2, 3], True), ("a strict subset", utxoRef 1, False)] $ \(selectionName, selection, isFinal) ->
      it ("retains observed fanout with no locally matching outputs after " <> name <> " when selecting " <> selectionName) $ do
        let remaining = utxoRefs [1, 2, 3]
            observation = observeTx $ OnPartialFanoutTx testHeadId (utxoRef 999)
            observedNode = applyInput initial observation
        restored <- either (fail . show) pure $ decodeFull' $ serialize' observedNode
        restored `shouldBe` observedNode
        restoredPhase restored `shouldBe` Just "PartialFanout"
        checkProgress restored mempty remaining expectedMode
        case restored.headState of
          FanoutProgress st -> st.fanoutDatum `shouldBe` DatumFanoutProgress
          _ -> fail "expected observed fanout progress"
        let command = ClientInput $ Client.PartialFanout selection
            outcome = update testEnvironment simpleLedger initialChainTime restored command
            selectedNode = aggregateState restored outcome
        checkProgress selectedNode mempty remaining (DistributingSelection selection)
        case selectedNode.headState of
          FanoutProgress st -> st.fanoutDatum `shouldBe` DatumFanoutProgress
          _ -> fail "expected observed fanout progress after selection"
        case outcome of
          Continue _ [OnChainEffect tx] -> do
            case (isFinal, tx) of
              (True, FinalPartialFanoutTx{utxoToDistribute}) ->
                utxoToDistribute `shouldBe` selection
              (False, PartialFanoutTx{utxoToDistribute, utxoForProof}) -> do
                utxoToDistribute `shouldBe` selection
                utxoForProof `shouldBe` remaining
              _ -> fail $ "unexpected fanout transaction for " <> selectionName <> ": " <> show tx
            let constructionError = if isFinal then FailedToConstructFanoutTx else FailedToConstructPartialFanoutTx
                failed = applyInput selectedNode $ Input.ChainInput $ PostTxError tx constructionError Nothing
            failed `shouldBe` selectedNode
            restoredPhase failed `shouldBe` Just "PartialFanout"
          _ -> fail $ "expected one fanout transaction, got " <> show outcome
        checkSteps restored [(reverted, "PartialFanout"), (finished, "Finalized")]

  forM_ [("automatic", AutoDrain), ("selective", DistributingSelection $ utxoRef 2), ("waiting", AwaitingSelection)] $ \(name, mode) ->
    it ("does not revert observed partial fanout while " <> name) $ do
      let before = Machine.apply closed $ observed mode
      checkSteps before [(reverted, "PartialFanout")]
      Machine.apply before reverted `shouldBe` before

  it "preserves distributed outputs across selections, further observations and rollback" $ do
    let nextSelection = HeadPartialFanoutSelected testHeadId (utxoRefs [2, 3]) (utxoRef 2)
        nextObservation = HeadPartialFannedOut testHeadId (utxoRef 2) (utxoRef 3) (SimpleChainState 3) AwaitingSelection
        rolledBack = ChainRolledBack (SimpleChainState 2)
        events = [nextSelection, nextObservation, rolledBack, HeadFanoutInitiated testHeadId (utxoRef 3), finished]
    checkSteps partial $ zip events ["PartialFanout", "PartialFanout", "PartialFanout", "PartialFanout", "Finalized"]
    checkProgress (Machine.apply partial nextSelection) (utxoRef 1) (utxoRefs [2, 3]) (DistributingSelection $ utxoRef 2)
    checkProgress (Machine.applyEvents partial [nextSelection, nextObservation, rolledBack]) (utxoRefs [1, 2]) (utxoRef 3) AwaitingSelection

  it "can finish a full fanout without entering partial fanout" $ do
    checkSteps closed [(finished, "Finalized")]
    checkSteps pending [(finished, "Finalized")]

  it "updates the contest deadline without leaving Closed" $ do
    let deadline = addUTCTime 60 initialChainTime
        contested = HeadContested testHeadId (SimpleChainState 3) deadline 1
    checkSteps closed [(contested, "Closed"), (finished, "Finalized")]
    case (Machine.apply closed contested).headState of
      Closed st -> (st.contestationDeadline, st.chainState) `shouldBe` (deadline, SimpleChainState 3)
      _ -> fail "contest must preserve Closed"

  it "retains the completed identity across checkpoints and rollback" $ do
    let rollback = ChainRolledBack $ SimpleChainState 2
    checkSteps partial [(finished, "Finalized"), (rollback, "Finalized")]
    Machine.applyEvents partial [finished, Checkpoint finalized, rollback]
      `shouldBe` Machine.apply finalized rollback
    headIdOf finalized.headState `shouldBe` Just testHeadId
    (Machine.apply finalized $ ChainRolledBack $ SimpleChainState 2).headState
      `shouldBe` Finalized FinalizedState{headId = testHeadId, chainState = SimpleChainState 2}

  it "does not reopen a finalized Head even for a different identity" $ do
    let input = DepositOutput{event = nextOpenEvent, deposits = mempty, settledDeposit = mempty}
        (result, next) = runIdentity $ Crem.run (Crem.Basic $ Head.machine finalized.headState) input
    result `shouldBe` finalized.headState
    inspectStates next `shouldBe` [([], Just "Finalized")]

  it "starts a separate Head at the node boundary and preserves tracked deposits" $ do
    let before :: NodeState SimpleTx
        before = finalized{deposits = generateWith arbitrary 42}
        after = Machine.apply before nextOpenEvent
    restoredPhase after `shouldBe` Just "Open"
    Machine.applyEvents before [nextOpenEvent, SnapshotRequestDecided 1]
      `shouldBe` Machine.apply after (SnapshotRequestDecided 1)
    checkSteps after [(SnapshotRequestDecided 1, "Open")]
    headIdOf after.headState `shouldBe` Just nextHeadId
    after.deposits `shouldBe` before.deposits

  it "accepts Init and observes initialization of a different Head after finalization" $ do
    let env = testEnvironment
        initInput :: Input SimpleTx
        initInput = ClientInput Client.Init
        parameters = HeadParameters{parties = env.party : env.otherParties, contestationPeriod = env.contestationPeriod, depositPeriod = env.depositPeriod}
        input = observeTx $ OnInitTx nextHeadId "new-seed" parameters env.participants
        outcome = update env simpleLedger initialChainTime finalized input
    update env simpleLedger initialChainTime finalized initInput
      `shouldBe` Continue [] [OnChainEffect $ InitTx env.participants parameters]
    headIdOf (aggregateState finalized outcome).headState `shouldBe` Just nextHeadId
    restoredPhase (aggregateState finalized outcome) `shouldBe` Just "Open"

  it "opens from Idle and restores checkpoints independently of lifecycle edges" $ do
    checkSteps inIdleState [(openEvent, "Open")]
    Machine.apply partial (Checkpoint opened) `shouldBe` opened
    Machine.applyEvents partial [Checkpoint opened, SnapshotRequestDecided 2]
      `shouldBe` Machine.apply opened (SnapshotRequestDecided 2)
    checkSteps opened [(SnapshotRequestDecided 2, "Open")]

  forM_ [("Idle", inIdleState), ("Open", opened), ("Closed", closed), ("PartialFanout", partial), ("Finalized", finalized)] $ \(phase, initial) ->
    it ("preserves Head and deposits across chain-time and sync updates in " <> phase) $ do
      let before :: NodeState SimpleTx
          before = initial{deposits = generateWith arbitrary 42}
          nextTime = addUTCTime 10 initialChainTime
          unsynced :: StateChanged SimpleTx
          unsynced = NodeUnsynced 5 initialChainTime 60
          tick = TickObserved 6 nextTime
          synced :: StateChanged SimpleTx
          synced = NodeSynced 6 nextTime 2
          catchingUp = Machine.applyEvents before [unsynced, tick]
          caughtUp = Machine.apply catchingUp synced
      catchingUp `shouldBe` NodeCatchingUp before.headState before.deposits before.headPolicies (ChainPointTime 6 nextTime 60)
      caughtUp `shouldBe` NodeInSync before.headState before.deposits before.headPolicies (ChainPointTime 6 nextTime 2)
      checkSteps before [(event, toText phase) | event <- [unsynced, tick, synced]]

  it "preserves the clock until a timed rollback observation and restores it from a checkpoint" $ do
    let before = NodeCatchingUp inIdleState.headState mempty Nothing (ChainPointTime 10 initialChainTime 15)
        opening :: StateChanged SimpleTx
        opening = openEvent{chainState = SimpleChainState 8}
        rollback = ChainRolledBack $ SimpleChainState 4
        rollbackClock = TickObserved 4 $ addUTCTime (-6) initialChainTime
        tick = TickObserved 12 $ addUTCTime 10 initialChainTime
        newHead = Machine.apply before opening
        protocolRewound = Machine.apply newHead rollback
        rewound = Machine.apply protocolRewound rollbackClock
        advanced = Machine.apply rewound tick
        restored = Machine.applyEvents advanced [Checkpoint rewound, SnapshotRequestDecided 1]
    newHead.chainPointTime `shouldBe` before.chainPointTime
    protocolRewound.chainPointTime `shouldBe` before.chainPointTime
    rewound.chainPointTime `shouldBe` ChainPointTime 4 (addUTCTime (-6) initialChainTime) 15
    restored.chainPointTime `shouldBe` rewound.chainPointTime
    syncedStatus restored `shouldBe` CatchingUp
    restored `shouldBe` Machine.apply rewound (SnapshotRequestDecided 1)
    checkSteps before [(opening, "Open"), (rollback, "Open"), (rollbackClock, "Open"), (tick, "Open")]

-- Retain the node runtime and inspect its component states, comparing with
-- serialized recovery after each event. Checkpoints and new-Head
-- resets belong to the separate node-boundary tests above.
checkSteps :: NodeState SimpleTx -> [(StateChanged SimpleTx, Text)] -> Expectation
checkSteps initial = void . foldM step (Machine.start initial)
 where
  step runtime (event, expected) = do
    restored <- either (fail . show) pure $ decodeFull' $ serialize' $ Machine.currentState runtime
    retained <- either (fail . show) pure $ decodeFull' $ serialize' event
    let updated = Machine.step runtime event
        node = Machine.currentState updated
    Machine.applyEvents initial [Checkpoint restored, retained] `shouldBe` node
    machinePhase updated `shouldBe` Just expected
    Machine.inspect updated `shouldBe` Machine.inspect (Machine.start node)
    pure updated

machinePhase :: Machine.Runtime tx -> Maybe Text
machinePhase = join . List.lookup "Head" . Machine.inspect

restoredPhase :: NodeState SimpleTx -> Maybe Text
restoredPhase = machinePhase . Machine.start

checkProgress :: NodeState SimpleTx -> UTxOType SimpleTx -> UTxOType SimpleTx -> FanoutMode SimpleTx -> Expectation
checkProgress node distributed remaining mode = case node.headState of
  FanoutProgress st -> (st.distributedOutputs, st.remainingOutputs, st.mode) `shouldBe` (distributed, remaining, mode)
  _ -> fail "expected partial fanout progress"

opened, closed, pending, partial, finalized :: NodeState SimpleTx
opened = Machine.apply (inOpenState [alice]) $ SnapshotRequestDecided 1
closed = inClosedState' [alice] $ ConfirmedSnapshot (testSnapshot 1 0 [] $ utxoRefs [1, 2, 3]) mempty
pending = Machine.apply closed initiated
partial = Machine.apply closed $ observed AwaitingSelection
finalized = Machine.apply partial finished

nextHeadId :: HeadId
nextHeadId = UnsafeHeadId "another-head"

nextOpenEvent :: StateChanged SimpleTx
nextOpenEvent = openEvent{headId = nextHeadId, headSeed = "new-seed"}

openEvent, initiated, selected, reverted, finished :: StateChanged SimpleTx
openEvent = case (inOpenState [alice]).headState of
  Open st -> HeadOpened st.parameters st.chainState st.headId st.headSeed [alice]
  _ -> error "fixture does not open a head"
initiated = HeadFanoutInitiated testHeadId $ utxoRefs [1, 2, 3]
selected = HeadPartialFanoutSelected testHeadId (utxoRefs [1, 2, 3]) (utxoRef 1)
reverted = HeadFanoutReverted testHeadId
finished = HeadFannedOut testHeadId (utxoRefs [1, 2, 3]) (SimpleChainState 4)

observed :: FanoutMode SimpleTx -> StateChanged SimpleTx
observed = HeadPartialFannedOut testHeadId (utxoRef 1) (utxoRefs [2, 3]) (SimpleChainState 2)

-- A fanout command can arrive before the deadline, while a candidate still
-- needs the signatures in a later contest to become confirmed.
closedWithCandidate :: Bool -> NodeState SimpleTx
closedWithCandidate ready = case closed.headState of
  Closed st -> closed{headState = Closed st{contestationDeadline = addUTCTime 600 initialChainTime, readyToFanoutSent = ready, unconfirmedSnapshot = Just candidate}}
  _ -> error "fixture does not close a head"

candidate :: Snapshot SimpleTx
candidate = testSnapshot 2 0 [] $ utxoRefs [1, 2, 3]

applyInput :: NodeState SimpleTx -> Input SimpleTx -> NodeState SimpleTx
applyInput node input = aggregateState node $ update testEnvironment simpleLedger initialChainTime node input
