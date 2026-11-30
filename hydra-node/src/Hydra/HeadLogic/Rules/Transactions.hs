{-# LANGUAGE OverloadedRecordDot #-}

module Hydra.HeadLogic.Rules.Transactions (
  ValidatedTransaction,
  validateTransaction,
  applyTransactionsProgram,
  checkTransactionOutputs,
  pruneTransactions,
  pruneSnapshotTransactions,
) where

import Data.Sequence qualified as Seq (
  Seq (Empty, (:<|)),
  empty,
  (<|),
 )
import Hydra.API.ServerOutput qualified as ServerOutput
import Hydra.Chain.ChainState (ChainSlot)
import Hydra.HeadLogic.Limits (SnapshotLimits)
import Hydra.HeadLogic.Outcome (Effect (ClientEffect))
import Hydra.HeadLogic.Policy (checkTransactionsAndUTxOPolicy)
import Hydra.HeadLogic.Program (
  Program,
  applyTransaction,
  emit,
  traceB,
 )
import Hydra.HeadLogic.Snapshot.Capacity (checkSnapshotCapacity)
import Hydra.HeadLogic.Transaction.Outputs (namesNoneOf)
import Hydra.HeadLogic.Validation (ValidatedTransaction (..))
import Hydra.Ledger (ValidationError (..))
import Hydra.Prelude
import Hydra.Tx (IsTx, UTxOType, txId, utxoFromTx)
import Hydra.Tx.Snapshot (Snapshot (..))

validateTransaction ::
  IsTx tx =>
  Text ->
  ChainSlot ->
  UTxOType tx ->
  tx ->
  Program tx (Either ValidationError (ValidatedTransaction tx))
validateTransaction decision slot before tx = do
  let collision = checkTransactionOutputs before tx
  void $ traceB decision (isRight collision)
  case collision of
    Left err -> pure $ Left err
    Right () -> fmap (ValidatedTransaction tx) <$> applyTransaction slot before tx

-- | Apply the same validation used for a transaction request to each member of
-- the snapshot in order, stopping at its first invalid transaction.
applyTransactionsProgram ::
  IsTx tx =>
  ChainSlot ->
  UTxOType tx ->
  [tx] ->
  Program tx (Either (tx, ValidationError) (UTxOType tx))
applyTransactionsProgram slot = go
 where
  go u [] = pure $ Right u
  go u (tx : rest) = do
    result <- validateTransaction "snapshot transaction outputs are fresh" slot u tx
    case result of
      Left err -> pure $ Left (tx, err)
      Right (ValidatedTransaction _ after) -> go after rest

checkTransactionOutputs ::
  IsTx tx =>
  UTxOType tx ->
  tx ->
  Either ValidationError ()
checkTransactionOutputs utxo tx
  | namesNoneOf (utxoFromTx tx) utxo = Right ()
  | otherwise = Left $ ValidationError "transaction creates an output the head already holds"

-- | Retain transactions that apply after every preceding retained transaction.
pruneTransactions ::
  IsTx tx =>
  SnapshotLimits ->
  ChainSlot ->
  Maybe (UTxOType tx) ->
  Maybe (UTxOType tx) ->
  UTxOType tx ->
  Seq tx ->
  Program tx (Seq tx)
pruneTransactions = pruneTransactionsChecking $ \_ _ -> pure True

-- | Rebase pending transactions on an accepted snapshot, reporting policy
-- failures without removing their payloads from the transaction registry.
pruneSnapshotTransactions ::
  IsTx tx =>
  SnapshotLimits ->
  ChainSlot ->
  Snapshot tx ->
  Seq tx ->
  Program tx (Seq tx)
pruneSnapshotTransactions limits slot snapshot =
  pruneTransactionsChecking checkPolicy limits slot snapshot.utxoToCommit snapshot.utxoToDecommit snapshot.utxo
 where
  checkPolicy before tx = do
    result <- checkTransactionsAndUTxOPolicy (before <> fold snapshot.utxoToCommit) (fold snapshot.utxoToDecommit) [tx]
    case result of
      Right () -> pure True
      Left (_, violation) -> do
        emit $
          ClientEffect $
            ServerOutput.TxPrunedByPolicy
              { headId = snapshot.headId
              , snapshotNumber = snapshot.number
              , prunedTransactionId = txId tx
              , policyViolation = violation
              }
        pure False

-- | Advance the ledger only when a transaction passes every check, so a
-- rejected transaction cannot affect the remaining candidates.
pruneTransactionsChecking ::
  IsTx tx =>
  (UTxOType tx -> tx -> Program tx Bool) ->
  SnapshotLimits ->
  ChainSlot ->
  Maybe (UTxOType tx) ->
  Maybe (UTxOType tx) ->
  UTxOType tx ->
  Seq tx ->
  Program tx (Seq tx)
pruneTransactionsChecking checkPolicy limits slot commit decommit = go
 where
  go _ Seq.Empty = pure Seq.empty
  go utxo (tx Seq.:<| rest) = do
    result <- applyTransactionsProgram slot utxo [tx]
    case result of
      Left _ -> go utxo rest
      Right after -> do
        disjoint <-
          traceB
            "pending transaction outputs avoid the carried deposit"
            (namesNoneOf (utxoFromTx tx) $ fold commit)

        fits <-
          traceB
            "pending transaction fits both fanout alternatives"
            (isRight $ checkSnapshotCapacity limits after commit decommit)

        if disjoint && fits
          then do
            allowed <- checkPolicy utxo tx
            if allowed
              then (tx Seq.<|) <$> go after rest
              else go utxo rest
          else go utxo rest
