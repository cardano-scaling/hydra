{-# LANGUAGE OverloadedRecordDot #-}

-- | Complete user-policy validation shared by snapshot proposers and signers.
-- Ledger applicability, deposit eligibility and capacity are checked by callers.
module Hydra.HeadLogic.Rules.SnapshotPolicy (
  Stage (..),
  SnapshotPolicyTopology,
  Candidate (..),
  Checked,
  checkedCandidate,
  Failure (..),
  workflow,
  validate,
  validateWithAdmittedDeposit,
) where

import Crem.Topology (Topology (Topology))
import Hydra.HeadLogic.Deposit qualified as Local
import Hydra.HeadLogic.Policy (checkDepositPolicy, checkTransactionPolicy, checkTransactionsAndUTxOPolicy, snapshotDecommitUTxO)
import Hydra.HeadLogic.Program (Program)
import Hydra.HeadLogic.Validation (ValidatedDeposit (..))
import Hydra.HeadLogic.Workflow (Transition, Workflow, branch, finish)
import Hydra.HeadLogic.Workflow qualified as Workflow
import Hydra.Prelude hiding (State)
import Hydra.Tx (IsTx (TxIdType), Snapshot (..), SnapshotVersion)
import Hydra.UserValidation (PolicyViolation)

data Stage
  = CheckDepositPolicy
  | CheckDecommitTransaction
  | CheckTransactionsAndUTxO
  | Accepted
  | Rejected
  deriving stock (Eq, Show, Enum, Bounded)

type SnapshotPolicyTopology =
  'Topology
    '[ '( 'CheckDepositPolicy, '[ 'CheckDecommitTransaction, 'Rejected])
     , '( 'CheckDecommitTransaction, '[ 'CheckTransactionsAndUTxO, 'Rejected])
     , '( 'CheckTransactionsAndUTxO, '[ 'Accepted, 'Rejected])
     ]

-- | Resolved contents of the next snapshot, relative to its confirmed predecessor.
-- Deposit outputs remain reserved, not spendable by the ordinary transactions.
data Candidate tx = Candidate
  { version :: SnapshotVersion
  , previous :: ~(Snapshot tx)
  , transactions :: [tx]
  , decommit :: Maybe tx
  , deposit :: Maybe (TxIdType tx, Local.Deposit tx)
  }

-- | Only this workflow constructs a successful policy result.
newtype Checked tx = Checked (Candidate tx)

checkedCandidate :: Checked tx -> Candidate tx
checkedCandidate (Checked candidate) = candidate

-- | The offending transaction, when present, and the policy rule it violates.
data Failure tx = Failure (Maybe tx) PolicyViolation

data State tx phase where
  Deposit :: State tx 'CheckDepositPolicy
  Decommit :: State tx 'CheckDecommitTransaction
  Transactions :: State tx 'CheckTransactionsAndUTxO
  Accept :: State tx 'Accepted
  Reject :: Failure tx -> State tx 'Rejected

stateStage :: State tx phase -> Stage
stateStage = \case
  Deposit -> CheckDepositPolicy
  Decommit -> CheckDecommitTransaction
  Transactions -> CheckTransactionsAndUTxO
  Accept -> Accepted
  Reject{} -> Rejected

workflow :: forall tx. IsTx tx => Candidate tx -> Workflow tx SnapshotPolicyTopology (Either (Failure tx) (Checked tx))
workflow candidate = Workflow.workflow (show . stateStage) Deposit (step candidate)

step :: IsTx tx => Candidate tx -> State tx from -> Transition tx SnapshotPolicyTopology (State tx) from (Either (Failure tx) (Checked tx))
step candidate = \case
  Deposit -> branch (Reject . Failure Nothing) (const Decommit) $
    case candidate.deposit of
      Just (depositId, observed)
        -- Carrying an authorised increment is settlement, not new admission.
        | candidate.version == candidate.previous.version
        , candidate.previous.depositTxId == Just depositId
        , candidate.previous.utxoToCommit == Just observed.deposited ->
            pure $ Right ()
        | otherwise -> checkDepositPolicy depositId observed
      Nothing -> pure $ Right ()
  Decommit ->
    branch
      (Reject . Failure candidate.decommit)
      (const Transactions)
      (maybe (pure $ Right ()) checkTransactionPolicy candidate.decommit)
  Transactions ->
    let (active, outgoing) = snapshotDecommitUTxO candidate.version candidate.previous candidate.decommit
        incoming = foldMap (Local.deposited . snd) candidate.deposit
     in branch
          (Reject . uncurry Failure)
          (const Accept)
          (checkTransactionsAndUTxOPolicy (active <> incoming) outgoing candidate.transactions)
  Accept -> finish Accept $ Right $ Checked candidate
  Reject failure -> finish (Reject failure) $ Left failure

validate :: IsTx tx => Candidate tx -> Program tx (Either (Failure tx) (Checked tx))
validate = Workflow.run . workflow

validateWithAdmittedDeposit ::
  IsTx tx =>
  SnapshotVersion ->
  Snapshot tx ->
  [tx] ->
  ValidatedDeposit tx ->
  Program tx (Either (Failure tx) (Checked tx))
validateWithAdmittedDeposit headVersion confirmed txs (ValidatedDeposit depositId observed) =
  Workflow.run $ Workflow.workflow (show . stateStage) Decommit $ step candidate
 where
  candidate = Candidate headVersion confirmed txs Nothing (Just (depositId, observed))
