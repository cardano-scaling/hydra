module Hydra.HeadLogic.Rules.Deposit where

import Crem.Topology (Topology (Topology))
import Hydra.HeadLogic.Limits (SnapshotLimits)
import Hydra.HeadLogic.Program (Program)
import Hydra.HeadLogic.Rules.Policy (checkDepositPolicy, checkDepositUTxO)
import Hydra.HeadLogic.Snapshot.Capacity (checkSnapshotCapacity)
import Hydra.HeadLogic.Validation (ValidatedDeposit (..))
import Hydra.HeadLogic.Workflow (Transition, Workflow, choose, finish, next)
import Hydra.HeadLogic.Workflow qualified as Workflow
import Hydra.Prelude hiding (State)
import Hydra.Tx.Accumulator (AccumulatorTooLarge)
import Hydra.Tx.IsTx (IsTx (TxIdType, UTxOType))
import Hydra.UserValidationRules (PolicyViolation)

data Failure
  = PolicyRejected PolicyViolation
  | CapacityExceeded AccumulatorTooLarge

data Stage
  = CheckDepositPolicy
  | CheckCandidateUTxO
  | CheckCapacity
  | Accepted
  | Skipped

type DepositTopology =
  'Topology
    '[ '( 'CheckDepositPolicy, '[ 'CheckCandidateUTxO, 'Skipped])
     , '( 'CheckCandidateUTxO, '[ 'CheckCapacity, 'Skipped])
     , '( 'CheckCapacity, '[ 'Accepted, 'Skipped])
     ]

deriving stock instance Eq Stage
deriving stock instance Show Stage
deriving stock instance Enum Stage
deriving stock instance Bounded Stage

data State tx phase where
  Policy :: State tx 'CheckDepositPolicy
  CandidateUTxO :: State tx 'CheckCandidateUTxO
  Capacity :: State tx 'CheckCapacity
  Accept :: State tx 'Accepted
  Skip :: Failure -> State tx 'Skipped

stateStage :: State tx phase -> Stage
stateStage = \case
  Policy -> CheckDepositPolicy
  CandidateUTxO -> CheckCandidateUTxO
  Capacity -> CheckCapacity
  Accept -> Accepted
  Skip{} -> Skipped

workflow ::
  forall tx.
  IsTx tx =>
  SnapshotLimits ->
  TxIdType tx ->
  UTxOType tx ->
  UTxOType tx ->
  Workflow tx DepositTopology (Either Failure (ValidatedDeposit tx))
workflow limits depositTxId active deposited = Workflow.workflow (show . stateStage) Policy step
 where
  step :: State tx from -> Transition tx DepositTopology (State tx) from (Either Failure (ValidatedDeposit tx))
  step = \case
    Policy -> choose $ do
      eviolation <- checkDepositPolicy depositTxId
      case eviolation of
        Left err -> pure $ next (Skip (PolicyRejected err))
        Right _ -> pure $ next CandidateUTxO
    CandidateUTxO -> choose $ do
      eviolation <- checkDepositUTxO active deposited
      case eviolation of
        Left err -> pure $ next (Skip (PolicyRejected err))
        Right _ -> pure $ next Capacity
    Capacity -> choose $ do
      let eviolation = checkSnapshotCapacity limits active (Just deposited) Nothing
      case eviolation of
        Left err -> pure $ next (Skip (CapacityExceeded err))
        Right _ -> pure $ next Accept
    Accept -> finish Accept $ Right $ ValidatedDeposit depositTxId deposited
    Skip failure -> finish (Skip failure) $ Left failure

validate ::
  IsTx tx =>
  SnapshotLimits ->
  TxIdType tx ->
  UTxOType tx ->
  UTxOType tx ->
  Program tx (Either Failure (ValidatedDeposit tx))
validate limits depositTxId active deposited =
  Workflow.run $ workflow limits depositTxId active deposited

selectDeposit ::
  IsTx tx =>
  SnapshotLimits ->
  UTxOType tx ->
  [(TxIdType tx, UTxOType tx)] ->
  Program tx (Maybe (ValidatedDeposit tx))
selectDeposit limits active pending =
  case pending of
    [] -> pure Nothing
    (depositTxId, deposited) : rest -> do
      eviolation <- validate limits depositTxId active deposited
      case eviolation of
        Right checked -> pure $ Just checked
        Left _ -> selectDeposit limits active rest
