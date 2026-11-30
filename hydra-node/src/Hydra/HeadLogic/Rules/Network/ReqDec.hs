{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Hydra.HeadLogic.Rules.Network.ReqDec (
  Stage (..),
  ReqDecTopology,
  Args (..),
  workflow,
) where

import Crem.Topology (Topology (Topology))
import Data.Map.Strict qualified as Map (lookup)
import Hydra.API.ServerOutput (DecommitInvalidReason (..))
import Hydra.Chain.ChainState (IsChainState)
import Hydra.HeadLogic.Input (TTL)
import Hydra.HeadLogic.Outcome (StateChanged (..), WaitReason (..))
import Hydra.HeadLogic.Program (
  Program,
  change,
  suspend,
  traceB,
 )
import Hydra.HeadLogic.Rules.Coordinated (broadcastSnapshot)
import Hydra.HeadLogic.Rules.Coordinated qualified as Staging (
  stage,
 )
import Hydra.HeadLogic.Rules.Decommit qualified as Admission
import Hydra.HeadLogic.Rules.Environment (
  RuleEnvironment (depositPeriod, party, snapshotLimits),
 )
import Hydra.HeadLogic.Rules.Policy (checkTransactionPolicy)
import Hydra.HeadLogic.Snapshot.Request (
  SnapshotRequest,
  buildRequest,
  currentRequestContext,
  isLeader,
  requestDepositTxId,
 )
import Hydra.HeadLogic.State (
  CoordinatedHeadState (
    CoordinatedHeadState,
    confirmedSnapshot,
    decommitTx,
    localUTxO,
    seenSnapshot
  ),
  OpenState (OpenState, coordinatedHeadState, headId, parameters),
  snapshotInFlight,
 )
import Hydra.HeadLogic.State.Coordinated qualified as Coordinated (
  recordDecommit,
  start,
 )
import Hydra.HeadLogic.Workflow (
  Transition,
  Workflow,
  choose,
  continue,
  finish,
  next,
 )
import Hydra.HeadLogic.Workflow qualified as Workflow (
  workflow,
 )
import Hydra.Ledger (ValidationError (PolicyValidationError))
import Hydra.Node.State (
  ChainPointTime (..),
  Deposit (..),
  PendingDeposits,
 )
import Hydra.Prelude hiding (State, handle, state)
import Hydra.Tx.Snapshot (Snapshot (..), getSnapshot)

data Stage = CheckCommit | ValidateDecommit | RecordAndRequest | Finished

type ReqDecTopology =
  'Topology
    '[ '( 'CheckCommit, '[ 'ValidateDecommit, 'Finished])
     , '( 'ValidateDecommit, '[ 'RecordAndRequest, 'Finished])
     , '( 'RecordAndRequest, '[ 'Finished])
     ]

deriving stock instance Eq Stage
deriving stock instance Show Stage
deriving stock instance Enum Stage
deriving stock instance Bounded Stage

data State tx phase where
  CommitCheck :: State tx 'CheckCommit
  Validate :: Maybe (SnapshotRequest tx, Bool) -> State tx 'ValidateDecommit
  Record :: Admission.ValidatedDecommit tx -> Maybe (SnapshotRequest tx, Bool) -> State tx 'RecordAndRequest
  Done :: State tx 'Finished

statePhase :: State tx phase -> Stage
statePhase = \case
  CommitCheck -> CheckCommit
  Validate{} -> ValidateDecommit
  Record{} -> RecordAndRequest
  Done -> Finished

data Args tx = Args
  { env :: ~RuleEnvironment
  , ttl :: ~TTL
  , chainPointTime :: ~ChainPointTime
  , pendingDeposits :: ~(PendingDeposits tx)
  , openState :: ~(OpenState tx)
  , transaction :: ~tx
  }

workflow :: forall tx. IsChainState tx => Args tx -> Workflow tx ReqDecTopology ()
workflow Args{chainPointTime = ChainPointTime{currentSlot, currentChainTime}, transaction = decommitTx, ..} =
  Workflow.workflow (show . statePhase) CommitCheck step
 where
  step :: State tx from -> Transition tx ReqDecTopology (State tx) from ()
  step = \case
    CommitCheck -> choose $ do
      eviolation <- checkTransactionPolicy decommitTx
      case eviolation of
        Left violation ->
          invalid
            DecommitTxInvalid
              { localUTxO = coordinatedHeadState.localUTxO
              , validationError = PolicyValidationError violation
              }
            $> next Done
        Right _ -> do
          selectedRequest <- prepareRequest
          let selectedDeposit = selectedRequest >>= requestDepositTxId . fst
          case selectedDeposit of
            Just depositTxId
              | Just Deposit{deposited = commitUTxO} <- Map.lookup depositTxId pendingDeposits -> do
                  void $ traceB "next snapshot carries a deposit" True
                  canRetry <- traceB "retry budget remains" (ttl > 0)
                  if canRetry
                    then suspend WaitOnUnresolvedCommit{commitUTxO}
                    else invalid DepositInFlight{depositTxId, commitUTxO} $> next Done
            _ ->
              traceB "next snapshot carries a deposit" False
                $> next (Validate selectedRequest)
    Validate selectedRequest -> choose $ do
      result <- Admission.validate env.snapshotLimits currentSlot coordinatedHeadState decommitTx
      case result of
        Right checked -> pure $ next $ Record checked selectedRequest
        Left (Admission.NotApplicable reason) -> notApplicable reason $> next Done
        Left (Admission.Invalid reason) -> invalid reason $> next Done
    Record checked selectedRequest -> continue (const Done) $ do
      void $ Staging.stage (Coordinated.start openState) $ Coordinated.recordDecommit checked
      noSnapshot <- traceB "no snapshot is in flight" (not $ snapshotInFlight seenSnapshot)
      when noSnapshot $ do
        leader <- traceB "this party leads the next snapshot" (isLeader parameters env.party nextSn)
        when leader $ do
          void $ traceB "snapshot request has useful work" (maybe False snd selectedRequest)
          forM_ selectedRequest $ \(request, useful) ->
            when useful $ broadcastSnapshot request
    Done -> finish Done ()

  invalid :: DecommitInvalidReason tx -> Program tx ()
  invalid decommitInvalidReason = change DecommitInvalid{..}
  notApplicable :: DecommitInvalidReason tx -> Program tx ()
  notApplicable reason = do
    canRetry <- traceB "retry budget remains" (ttl > 0)
    if canRetry then suspend $ WaitOnNotApplicableDecommitTx reason else invalid reason
  prepareRequest =
    buildRequest env.snapshotLimits $
      currentRequestContext
        env.depositPeriod
        currentChainTime
        pendingDeposits
        coordinatedHeadState{decommitTx = Just decommitTx}

  previous = getSnapshot confirmedSnapshot
  nextSn = previous.number + 1
  CoordinatedHeadState{confirmedSnapshot, seenSnapshot} = coordinatedHeadState
  OpenState{headId, parameters, coordinatedHeadState} = openState
