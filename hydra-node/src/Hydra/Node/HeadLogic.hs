{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}

-- | Cardano runtime wiring and compatibility entry points for the pure core.
module Hydra.Node.HeadLogic (
  module Hydra.Node.HeadLogic,
  module Hydra.HeadLogic,
  module Hydra.Node.HeadLogic.Configuration,
) where

import Hydra.Chain.ChainState (IsChainState (..))
import Hydra.HeadLogic
import Hydra.HeadLogic.Interpreter qualified as Interpreter
import Hydra.HeadLogic.Policy (localPolicyUTxO)
import Hydra.HeadLogic.Rules.Chain.Fanout qualified as ChainFanout
import Hydra.HeadLogic.Rules.Fanout qualified as Fanout
import Hydra.HeadLogic.Rules.Input qualified as Input
import Hydra.HeadLogic.Snapshot.Cached qualified as Cached
import Hydra.HeadLogic.State.Node qualified as NodeMachine
import Hydra.HeadLogic.Workflow qualified as Workflow (run)
import Hydra.Ledger (Ledger)
import Hydra.Node.Environment (Environment)
import Hydra.Node.HeadLogic.Configuration
import Hydra.Node.State (NodeState (..))
import Hydra.Prelude
import Hydra.Tx (IsTx, Snapshot (..), UTxOType, getSnapshot)
import Hydra.UserValidationRules (PolicyContext (..), UTxOValidation (..), UserValidation (..), preparePolicyContext)

-- | The node and tools execute the same admission checks and rule programs.
update :: IsChainState tx => Environment -> Ledger tx -> UTCTime -> NodeState tx -> Input tx -> Outcome tx
update env ledger = updateWithConfig (interpreterConfig env ledger) env

-- | Supply runtime capabilities while keeping the same rule program.
updateWithConfig :: IsChainState tx => Interpreter.InterpreterConfig tx -> Environment -> UTCTime -> NodeState tx -> Input tx -> Outcome tx
updateWithConfig config env now st input =
  Interpreter.runProgram config $
    Workflow.run $
      Input.workflow Input.Args{env = ruleEnvironment env, nodeState = st, ..}

onClosedChainPartialFanoutTx ::
  IsTx tx =>
  Interpreter.InterpreterConfig tx ->
  ClosedState tx ->
  -- | New chain state
  ChainStateType tx ->
  -- | UTxO distributed in this partial fanout (keyed by new TxIn; values preserve duplicates)
  UTxOType tx ->
  Outcome tx
onClosedChainPartialFanoutTx config st cs utxo =
  Interpreter.runProgram config $
    ChainFanout.onClosedChainPartialFanoutTx st cs utxo

repostFanoutStep :: IsTx tx => Interpreter.InterpreterConfig tx -> PartialFanoutState tx -> Outcome tx
repostFanoutStep config st =
  Interpreter.runProgram config $
    Fanout.repostFanoutStep st

-- | Runtime-only context for the current local policy view. It is rebuilt from
-- recovered state on first use and is never part of an event or checkpoint.
prepareLocalPolicyContext :: IsTx tx => Maybe (UserValidation tx) -> NodeState tx -> Maybe (PolicyContext tx) -> Maybe (PolicyContext tx)
prepareLocalPolicyContext validation nodeState cached = do
  rules <- validation
  pure $ fromMaybe (uncurry (preparePolicyContext rules) view) cached
 where
  view = case headState nodeState of
    Open OpenState{coordinatedHeadState} -> localPolicyUTxO coordinatedHeadState
    _ -> (mempty, mempty)

withLocalPolicyContext :: Maybe (UserValidation tx) -> Maybe (PolicyContext tx) -> Maybe (UserValidation tx)
withLocalPolicyContext validation context = attachContext <$> validation
 where
  attachContext rules = rules{utxoValidation = rules.utxoValidation{localPolicyContext = context}}

-- | Advance source state and its derived context together. Ordinary accepted
-- transactions update only affected outputs. Replacements and settlement
-- transitions rebuild from the resulting state; unknown events also rebuild.
aggregateStateWithPolicy :: IsChainState tx => Maybe (UserValidation tx) -> NodeState tx -> Maybe (PolicyContext tx) -> Outcome tx -> (NodeState tx, Maybe (PolicyContext tx))
aggregateStateWithPolicy _ initial Nothing outcome = (aggregateState initial outcome, Nothing)
aggregateStateWithPolicy validation initial context outcome =
  first NodeMachine.currentState $ foldl' apply (NodeMachine.start initial, context) $ case outcome of
    Continue{stateChanges} -> stateChanges
    Wait{stateChanges} -> stateChanges
    Error{} -> []
 where
  apply (runtime, cached) change =
    let nodeState = NodeMachine.currentState runtime
        nextRuntime = NodeMachine.step runtime change
        next = NodeMachine.currentState nextRuntime
        nextContext
          | TransactionAppliedToLocalUTxO{headId, tx} <- change
          , headIdOf nodeState.headState == Just headId
          , canAdvancePolicyContext nodeState =
              (\current -> current.applyPolicyTx tx) <$> cached
          | unchangedPolicyView change = cached
          | otherwise = prepareLocalPolicyContext validation next Nothing
     in (nextRuntime, nextContext)

  -- A local transaction advances the cached view directly only when no queued
  -- decommit or reserved incoming deposit changes how its outputs are counted.
  canAdvancePolicyContext :: IsTx tx => NodeState tx -> Bool
  canAdvancePolicyContext nodeState = case headState nodeState of
    Open OpenState{coordinatedHeadState = chs} ->
      let snapshot = case chs.seenSnapshot of
            SeenSnapshot{cachedSnapshot = seen} -> Cached.snapshot seen
            _ -> getSnapshot chs.confirmedSnapshot
       in isNothing chs.decommitTx
            && (chs.version /= snapshot.version || isNothing snapshot.utxoToCommit)
    _ -> False

  unchangedPolicyView :: StateChanged tx -> Bool
  unchangedPolicyView = \case
    TransactionReceived{} -> True
    PartySignedSnapshot{} -> True
    DepositRecorded{} -> True
    DepositActivated{} -> True
    DepositExpired{} -> True
    TickObserved{} -> True
    ChainRolledBack{} -> True
    NodeSynced{} -> True
    NodeUnsynced{} -> True
    HeadPolicyBound{} -> True
    HeadIsReadyToFanout{} -> True
    IgnoredHeadInitializing{} -> True
    TxInvalid{} -> True
    NetworkConnected -> True
    NetworkDisconnected -> True
    NetworkVersionMismatch{} -> True
    NetworkClusterIDMismatch{} -> True
    NetworkBroadcastStalled{} -> True
    NetworkBroadcastResumed -> True
    PeerConnected{} -> True
    PeerDisconnected{} -> True
    _ -> False
