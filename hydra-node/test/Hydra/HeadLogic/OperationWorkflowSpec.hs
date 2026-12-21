{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Hydra.HeadLogic.OperationWorkflowSpec (spec) where

import Cardano.Binary (decodeFull', serialize')
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Hydra.API.ClientInput qualified as Client
import Hydra.API.ServerOutput qualified as Server
import Hydra.Agda.OffChainReference qualified as Agda
import Hydra.Chain (ChainEvent (..), OnChainTx (..), PostChainTx (FinalPartialFanoutTx))
import Hydra.Chain.ChainState (ChainSlot (..))
import Hydra.HeadLogic.Error (LogicError (AssertionFailed))
import Hydra.HeadLogic.Interpreter qualified as Interpreter
import Hydra.HeadLogic.Program (reject)
import Hydra.HeadLogic.Rules.Chain.Deposits qualified as Deposits
import Hydra.HeadLogic.Rules.Input qualified as Input
import Hydra.HeadLogic.Rules.Network.AckSn qualified as AckSn
import Hydra.HeadLogic.State (HeadState (FanoutProgress), OnChainFanoutDatum (DatumFanoutProgress), PartialFanoutState (distributedOutputs, fanoutDatum, remainingOutputs))
import Hydra.HeadLogic.Trace (TraceStep (..))
import Hydra.HeadLogic.Workflow qualified as Workflow
import Hydra.HeadLogicSpec (inIdleState, withAccumulators)
import Hydra.Ledger.Simple (SimpleTx (..), simpleLedger)
import Hydra.Network.Message (Message (ReqSn))
import Hydra.Node.Environment (Environment (depositActivation, depositPeriod, unsyncedPeriod))
import Hydra.Node.HeadLogic (CoordinatedHeadState (..), Effect (..), Input (..), OpenState (..), Outcome (..), StateChanged (..), aggregateState, mkSeenSnapshot, ruleEnvironment)
import Hydra.Node.State (ChainPointTime (..), Deposit (..), DepositStatus (..), NodeState (..), SyncedStatus (..), initialChainTime, syncedStatus, trackedFromPending)
import Hydra.Node.UnsyncedPeriod (UnsyncedPeriod (..))
import Hydra.Prelude hiding (label, state, trace)
import Hydra.Tx.Crypto (aggregate, sign)
import Hydra.Tx.DepositPeriod qualified as DepositPeriod
import Hydra.Tx.Snapshot (Snapshot (..))
import Test.Hydra.HeadLogic.InputFixtures qualified as Inputs
import Test.Hydra.HeadLogic.Interpreter (testInterpreterConfig)
import Test.Hydra.HeadLogic.Scenario qualified as Scenario
import Test.Hydra.Ledger.Simple (utxoRef)
import Test.Hydra.Prelude (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hydra.Tx.Fixture (alice, aliceSk, bob, bobSk, carol, carolSk)

spec :: Spec
spec = describe "operation workflow boundaries" $ do
  it "keeps recovery clock coherent across a shallow rollback without another tick" $ do
    let at = flip addUTCTime initialChainTime
        runNow = runAt env{unsyncedPeriod = UnsyncedPeriod 60} (at 105)
        deposit = Deposit open.headId (utxoRef 7) initialChainTime (at 100) Expired mempty
        before = Scenario.initialNode{deposits = trackedFromPending $ Map.singleton 7 deposit}
        ticked = aggregateState before $ fst $ runNow before $ ChainInput $ Tick (at 105) 105
        (rolledBack, _) = runNow ticked $ ChainInput $ Rollback (at 95) 95 95
        after = aggregateState ticked rolledBack
    syncedStatus after `shouldBe` InSync
    fst (runNow after $ ClientInput $ Client.Recover 7)
      `shouldBe` Continue [] [ClientEffect $ Server.RejectRecoverBeforeDeadline 7 (at 100)]
    after.chainPointTime.currentSlot `shouldBe` 95
    after.chainPointTime.currentChainTime `shouldBe` at 95
    changes <- case rolledBack of
      Continue events [] -> pure events
      other -> fail $ "expected rollback events without effects, got " <> show other
    replayed <- either (fail . show) pure $ decodeFull' $ serialize' changes
    aggregateState ticked (Continue replayed []) `shouldBe` after
    restored <- either (fail . show) pure $ decodeFull' $ serialize' after
    fst (runNow restored $ ClientInput $ Client.Recover 7)
      `shouldBe` Continue [] [ClientEffect $ Server.RejectRecoverBeforeDeadline 7 (at 100)]

  it "keeps the observed clock pair when opening at a newer protocol state" $ do
    let ticked = aggregateState inIdleState $ Continue [TickObserved 100 (addUTCTime 100 initialChainTime)] []
        opened = aggregateState ticked $ Continue [HeadOpened open.parameters 105 open.headId open.headSeed Scenario.scenarioParties] []
    opened.chainPointTime `shouldBe` ticked.chainPointTime

  it "uses the actual rollback clock when the restored protocol state is older" $ do
    let at = flip addUTCTime initialChainTime
        runNow = runAt env{unsyncedPeriod = UnsyncedPeriod 60} (at 105)
        before = aggregateState Scenario.initialNode $ Continue [TickObserved 105 (at 105)] []
        (outcome, _) = runNow before $ ChainInput $ Rollback (at 95) 95 80
        after = aggregateState before outcome
    syncedStatus after `shouldBe` InSync
    after.chainPointTime.currentSlot `shouldBe` 95
    after.chainPointTime.currentChainTime `shouldBe` at 95
    outcome `shouldBe` Continue [ChainRolledBack 80, TickObserved 95 (at 95)] []

  it "keeps complete clock observations through event prefixes and replay" $
    forM_ [(previous, observed) | previous <- [0, 100], observed <- [0, 95, 105]] $ \(previous, observed) -> do
      let at = flip addUTCTime initialChainTime
          old = Agda.ChainClock previous (previous + 1000)
          new = Agda.ChainClock observed (observed + 1000)
          before = aggregateState inIdleState $ Continue [TickObserved (fromInteger previous) (at $ fromInteger previous + 1000)] []
          events =
            [ (HeadOpened open.parameters (fromInteger observed) open.headId open.headSeed Scenario.scenarioParties, Nothing)
            , (ChainRolledBack $ fromInteger observed, Nothing)
            , (TickObserved (fromInteger observed) (at $ fromInteger observed + 1000), Just new)
            , (NodeUnsynced (fromInteger previous) (at $ fromInteger previous + 1000) 60, Just old)
            , (NodeSynced (fromInteger observed) (at $ fromInteger observed + 1000) 0, Just new)
            ]
          expected = scanl Agda.chainClockRef old (snd <$> events)
          actual = scanl (\node event -> aggregateState node $ Continue [event] []) before (fst <$> events)
          project :: NodeState SimpleTx -> Agda.HsChainClock
          project node = case node.chainPointTime.currentSlot of
            ChainSlot slot -> Agda.ChainClock (toInteger slot) (round $ node.chainPointTime.currentChainTime `diffUTCTime` initialChainTime)
      project <$> actual `shouldBe` expected
      replayed <- either (fail . show) pure $ decodeFull' $ serialize' (fst <$> events)
      let restored = scanl (\node event -> aggregateState node $ Continue [event] []) before replayed
      restored `shouldBe` actual

  it "records fanout intent before posting and rejects an empty selection without intent" $ do
    forM_ ["fanout-request", "fanout-selection"] $ \name -> do
      (_, trace) <- fixture name
      signals trace `shouldBe` [Changed "head fanout initiated", Emitted "post full fanout"]
    (refused, trace) <- fixture "fanout-empty-selection"
    signals trace `shouldBe` [Emitted "client effect"]
    refused `shouldSatisfy` \case Continue [] [ClientEffect Server.CommandFailed{}] -> True; _ -> False

  it "plans and reposts against the observed datum when distribution matches no local outputs" $ do
    (before, input) <- example "fanout-passive-observer"
    observed <- case input of
      ChainInput observation@Observation{observedTx = tx@OnPartialFanoutTx{}} ->
        pure $ ChainInput observation{observedTx = tx{distributedOutputs = utxoRef 999}}
      _ -> fail "expected partial fanout observation"
    let node = aggregateState before $ fst $ run before observed
    progress <- case node.headState of
      FanoutProgress st -> pure st
      _ -> fail "expected partial fanout state"
    progress.distributedOutputs `shouldBe` mempty
    progress.fanoutDatum `shouldBe` DatumFanoutProgress
    let (planned, _) = run node $ ClientInput $ Client.PartialFanout progress.remainingOutputs
        selected = aggregateState node planned
    transaction <- case planned of
      Continue _ [OnChainEffect tx@FinalPartialFanoutTx{}] -> pure tx
      _ -> fail $ "expected final partial fanout, got " <> show planned
    restored <- either (fail . show) pure $ decodeFull' $ serialize' selected
    -- Rollback retains the protocol phase; this checks the selected transaction
    -- kind without claiming to reconcile fanout against a divergent chain.
    case fst $ run restored $ ChainInput $ Rollback initialChainTime 0 0 of
      Continue _ effects -> [tx | OnChainEffect tx <- effects] `shouldBe` [transaction]
      other -> fail $ "expected fanout re-post, got " <> show other

  it "verifies and adopts before clearing local work, reporting invalid side-loads as client refusals" $ do
    (_, trace) <- fixture "side-load-current"
    signals trace `shouldBe` [PrimitiveCalled "verify multisignature", Changed "snapshot confirmed", Changed "local state cleared"]
    (refused, invalidTrace) <- fixture "side-load-invalid-signatures"
    signals invalidTrace `shouldBe` [PrimitiveCalled "verify multisignature", Emitted "client effect"]
    refused `shouldSatisfy` \case Continue [] [ClientEffect Server.SideLoadSnapshotRejected{}] -> True; _ -> False

  it "retains close and contest observations after failed certificate verification" $
    forM_ [("close-adopt", "head closed"), ("contest-adopt", "head contested")] $ \(name, event) -> do
      (before, input) <- example name
      let original = run before input
      signals (snd original) `shouldBe` [PrimitiveCalled "verify multisignature", Changed "snapshot confirmed", Changed event]
      invalid <- case input of
        ChainInput Observation{observedTx = OnCloseTx hid sn deadline _, newChainState} -> pure $ ChainInput $ Observation (OnCloseTx hid sn deadline $ aggregate []) newChainState
        ChainInput Observation{observedTx = OnContestTx hid sn deadline _, newChainState} -> pure $ ChainInput $ Observation (OnContestTx hid sn deadline $ aggregate []) newChainState
        _ -> fail "expected a close or contest observation"
      let (outcome, trace) = run before invalid
      signals trace `shouldBe` [PrimitiveCalled "verify multisignature", Changed event]
      outcome `shouldSatisfy` \case Continue [_] [] -> True; _ -> False

  it "publishes the incremental effect after confirmation and before requesting the next round" $ do
    let tx = Scenario.transactionOne
        snapshot = withAccumulators $ Scenario.initialSnapshot{number = 1, utxoToCommit = Just (utxoRef 42), depositTxId = Just 42}
        base = Scenario.openState Scenario.initialNode
        state = base{coordinatedHeadState = base.coordinatedHeadState{seenSnapshot = mkSeenSnapshot snapshot $ Map.fromList [(alice, sign aliceSk snapshot), (bob, sign bobSk snapshot)], localUTxO = utxoRef 2, localTxs = Seq.singleton tx, allTxs = Map.singleton 1 tx, currentDepositTxId = Just 42}}
        pending = Map.singleton 42 $ Deposit base.headId (utxoRef 42) initialChainTime (addUTCTime 10000 initialChainTime) Active mempty
        program = Workflow.run $ AckSn.workflow AckSn.Args{env = ruleEnvironment $ Scenario.environment 1, chainPointTime = Scenario.initialNode.chainPointTime, pendingDeposits = pending, openState = state, sender = carol, signed = sign carolSk snapshot, snapshotNumber = 1}
        (outcome, trace) = Interpreter.traceProgram (testInterpreterConfig simpleLedger) program
    outcome `shouldSatisfy` \case Continue [PartySignedSnapshot{}, SnapshotConfirmed{}, CommitApproved{}, SnapshotRequestDecided{}] [OnChainEffect{}, NetworkEffect ReqSn{}] -> True; _ -> False
    signals trace `shouldBe` [Changed "party signed snapshot", PrimitiveCalled "verify multisignature", Changed "snapshot confirmed", Changed "commit approved", Emitted "post increment", Changed "snapshot request decided", Emitted "broadcast ReqSn"]

  it "returns the same deposit statuses that replay retains, including backwards time" $
    forM_ [(old, computed) | old <- [Inactive, Active, Expired], computed <- [Inactive, Active, Expired]] $ \(old, computed) -> do
      let now = initialChainTime
          activation = DepositPeriod.toNominalDiffTime env.depositActivation
          expiry = DepositPeriod.toNominalDiffTime env.depositPeriod
          created = addUTCTime (if computed == Active then negate activation - 1 else 0) now
          deadline = addUTCTime (if computed == Expired then expiry - 1 else expiry + 100) now
          deposit = Deposit open.headId (utxoRef 7) created deadline old mempty
          before = Scenario.initialNode{deposits = trackedFromPending $ Map.singleton 7 deposit}
          expected = Agda.effectiveDepositStatusRef (statusRef old) (statusRef computed)
          program = do
            effective <- Deposits.updateDepositStates (ruleEnvironment env) before.pendingDeposits now
            unless ((statusRef . (.status) <$> Map.lookup 7 effective) == Just expected) $
              reject $
                AssertionFailed "tick result differs from the retained status projection"
          outcome = Interpreter.runProgram (testInterpreterConfig simpleLedger) program
      outcome `shouldSatisfy` \case Continue _ [] -> True; _ -> False
      (statusRef . (.status) <$> Map.lookup 7 (aggregateState before outcome).pendingDeposits) `shouldBe` Just expected

  it "uses a retained active status when selecting work after time moves backwards" $ do
    let deposit = Deposit open.headId (utxoRef 7) initialChainTime (addUTCTime 10000 initialChainTime) Active mempty
        before = Scenario.initialNode{deposits = trackedFromPending $ Map.singleton 7 deposit}
        (outcome, _) = run before $ ChainInput $ Tick initialChainTime 0
    outcome `shouldSatisfy` \case
      Continue [TickObserved{}, SnapshotRequestDecided{}] [NetworkEffect (ReqSn _ _ _ Nothing (Just 7))] -> True
      _ -> False
 where
  env = Scenario.environment 0
  open = Scenario.openState Scenario.initialNode

example :: Text -> IO (NodeState SimpleTx, Input SimpleTx)
example name = case [(before, input) | (label, before, input) <- Inputs.examples, name == label] of
  [value] -> pure value
  _ -> fail $ "missing or ambiguous input fixture: " <> toString name

fixture :: Text -> IO (Outcome SimpleTx, [TraceStep])
fixture name = do
  (before, input) <- example name
  either (fail . toString) pure $ Inputs.checkInput (Scenario.environment 0) initialChainTime before input

run :: NodeState SimpleTx -> Input SimpleTx -> (Outcome SimpleTx, [TraceStep])
run = runAt (Scenario.environment 0) initialChainTime

runAt :: Environment -> UTCTime -> NodeState SimpleTx -> Input SimpleTx -> (Outcome SimpleTx, [TraceStep])
runAt env now before input = Interpreter.traceProgram (testInterpreterConfig simpleLedger) $ Workflow.run $ Input.workflow Input.Args{env = ruleEnvironment env, now, nodeState = before, input}

signals :: [TraceStep] -> [TraceStep]
signals = filter $ \case Changed{} -> True; Emitted{} -> True; PrimitiveCalled{} -> True; _ -> False

statusRef :: DepositStatus -> Agda.HsDepositStatus
statusRef = \case Inactive -> Agda.InactiveS; Active -> Agda.ActiveS; Expired -> Agda.ExpiredS
