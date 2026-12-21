module Hydra.HeadLogic.Rules.Deposit where

import Crem.Topology (Topology (Topology))
import Hydra.HeadLogic.Deposit (Deposit (..))
import Hydra.HeadLogic.Limits (SnapshotLimits)
import Hydra.HeadLogic.Policy (checkDepositPolicy, checkDepositUTxO)
import Hydra.HeadLogic.Program (Program)
import Hydra.HeadLogic.Snapshot.Capacity (checkSnapshotCapacity)
import Hydra.HeadLogic.Validation (ValidatedDeposit (..))
import Hydra.HeadLogic.Workflow (Transition, Workflow, branch, finish)
import Hydra.HeadLogic.Workflow qualified as Workflow
import Hydra.Prelude hiding (State)
import Hydra.Tx.Accumulator (AccumulatorTooLarge)
import Hydra.Tx.IsTx (IsTx (TxIdType, UTxOType))
import Hydra.UserValidation (PolicyViolation)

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
  Deposit tx ->
  Workflow tx DepositTopology (Either Failure (ValidatedDeposit tx))
workflow limits depositTxId active deposit@Deposit{deposited} = Workflow.workflow (show . stateStage) Policy step
 where
  step :: State tx from -> Transition tx DepositTopology (State tx) from (Either Failure (ValidatedDeposit tx))
  step = \case
    Policy -> branch (Skip . PolicyRejected) (const CandidateUTxO) $ checkDepositPolicy depositTxId deposit
    CandidateUTxO -> branch (Skip . PolicyRejected) (const Capacity) $ checkDepositUTxO active deposited
    Capacity -> branch (Skip . CapacityExceeded) (const Accept) $ pure $ checkSnapshotCapacity limits active (Just deposited) Nothing
    Accept -> finish Accept $ Right $ ValidatedDeposit depositTxId deposit
    Skip failure -> finish (Skip failure) $ Left failure

validate ::
  IsTx tx =>
  SnapshotLimits ->
  TxIdType tx ->
  UTxOType tx ->
  Deposit tx ->
  Program tx (Either Failure (ValidatedDeposit tx))
validate limits depositTxId active deposit =
  Workflow.run $ workflow limits depositTxId active deposit
