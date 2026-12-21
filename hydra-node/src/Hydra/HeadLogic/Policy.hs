{-# LANGUAGE OverloadedRecordDot #-}

module Hydra.HeadLogic.Policy where

import Hydra.HeadLogic.Deposit (Deposit (..))
import Hydra.HeadLogic.Program (Program, getUserValidation)
import Hydra.HeadLogic.Snapshot.Cached qualified as Cached
import Hydra.HeadLogic.Snapshot.Settlement (settledUTxO)
import Hydra.HeadLogic.State (CoordinatedHeadState (..), SeenSnapshot (..))
import Hydra.Prelude
import Hydra.Tx (IsTx (TxIdType), Snapshot (..), SnapshotVersion, UTxOType, applyTxTo, getSnapshot, utxoFromTx, withoutUTxO)
import Hydra.UserValidation (PolicyContext (..), PolicyViolation, UserValidation (..), localPolicyContextFor, preparePolicyContext)

-- | Check policy rules on the transaction itself, without checking its UTxO
-- effects or ledger validity.
checkTransactionPolicy :: tx -> Program tx (Either PolicyViolation ())
checkTransactionPolicy tx = do
  mvalidation <- getUserValidation
  case mvalidation of
    Nothing -> pure (Right ())
    Just UserValidation{validateTransaction} -> pure $ validateTransaction tx

-- | Check UTxO policy after an ordinary transaction, including reserved deposits
-- and outgoing decommit outputs. The head state and existing context are unchanged.
checkTransactionUTxO :: IsTx tx => CoordinatedHeadState tx -> tx -> Program tx (Either PolicyViolation ())
checkTransactionUTxO chs tx = do
  mvalidation <- getUserValidation
  case mvalidation of
    Nothing -> pure (Right ())
    Just validation ->
      let current = localPolicyContextFor validation $ localPolicyUTxO chs
          candidate = current.applyPolicyTx tx
       in pure candidate.policyResult

-- | Return the local policy view as (active plus incoming outputs, outgoing outputs).
-- Use confirmed or seen reservations and account for a queued decommit.
localPolicyUTxO :: IsTx tx => CoordinatedHeadState tx -> (UTxOType tx, UTxOType tx)
localPolicyUTxO chs =
  (active <> incoming, outgoing)
 where
  snapshot = case chs.seenSnapshot of
    SeenSnapshot{cachedSnapshot = seen} -> Cached.snapshot seen
    _ -> getSnapshot chs.confirmedSnapshot
  incoming
    | chs.version == snapshot.version = fold snapshot.utxoToCommit
    | otherwise = mempty
  -- A signed decommit takes precedence over a locally queued one.
  (active, outgoing)
    | chs.version == snapshot.version, Just withdrawn <- snapshot.utxoToDecommit = (chs.localUTxO, withdrawn)
    | Just tx <- chs.decommitTx = (applyTxTo tx chs.localUTxO `withoutUTxO` utxoFromTx tx, utxoFromTx tx)
    | otherwise = (chs.localUTxO, mempty)

-- | Check UTxO policy after a proposed decommit, including reserved deposits.
-- Treat its outputs as outgoing rather than active; transaction rules are separate.
checkDecommitUTxO :: IsTx tx => CoordinatedHeadState tx -> tx -> Program tx (Either PolicyViolation ())
checkDecommitUTxO chs tx = do
  mvalidation <- getUserValidation
  case mvalidation of
    Nothing -> pure (Right ())
    Just validation -> do
      let (active, outgoing) = localPolicyUTxO chs
      let decommitUTxO = utxoFromTx tx
      let after = applyTxTo tx active
      let inHead = after `withoutUTxO` decommitUTxO
      let allOutgoing = outgoing <> decommitUTxO
      pure $ policyResult $ preparePolicyContext validation inHead allOutgoing

-- | Check the deposit ID and witnesses observed on the local chain.
-- Deposit outputs are checked separately.
checkDepositPolicy :: TxIdType tx -> Deposit tx -> Program tx (Either PolicyViolation ())
checkDepositPolicy txid Deposit{depositSigners} = do
  mvalidation <- getUserValidation
  case mvalidation of
    Nothing -> pure (Right ())
    Just UserValidation{validateDeposit} ->
      pure $ validateDeposit txid depositSigners

-- | Check UTxO policy on active outputs plus the proposed deposit outputs.
-- This view has no outgoing decommit; deposit admission is checked separately.
checkDepositUTxO ::
  IsTx tx =>
  UTxOType tx ->
  UTxOType tx ->
  Program tx (Either PolicyViolation ())
checkDepositUTxO active deposited = do
  mvalidation <- getUserValidation
  case mvalidation of
    Nothing -> pure (Right ())
    Just validation -> do
      let PolicyContext{policyResult} = preparePolicyContext validation (active <> deposited) mempty
      pure policyResult

-- | Check each ordinary transaction's rules and resulting UTxO policy in order.
-- Stop at the first failure; an empty list checks the starting UTxO instead.
checkTransactionsAndUTxOPolicy ::
  UTxOType tx ->
  UTxOType tx ->
  [tx] ->
  Program tx (Either (Maybe tx, PolicyViolation) ())
checkTransactionsAndUTxOPolicy active outgoing txs = do
  mvalidation <- getUserValidation
  case mvalidation of
    Nothing -> pure (Right ())
    Just validation -> pure $ do
      let initial = preparePolicyContext validation active outgoing
          check current tx = do
            first (Just tx,) $ validateTransaction validation tx
            let candidate = applyPolicyTx current tx
            first (Just tx,) $ policyResult candidate
            pure candidate
      case txs of
        [] -> first (Nothing,) $ policyResult initial
        _ -> void $ foldlM check initial txs

-- | Compute active and outgoing outputs for a snapshot's optional decommit.
-- Apply new decommits once; carried decommits are already applied.
-- Incoming deposits and ordinary transactions are handled separately.
snapshotDecommitUTxO ::
  IsTx tx =>
  SnapshotVersion ->
  Snapshot tx ->
  Maybe tx ->
  (UTxOType tx, UTxOType tx)
snapshotDecommitUTxO version snapshot decommit =
  case decommit of
    Just tx
      | version /= snapshot.version || isNothing snapshot.utxoToDecommit ->
          ( applyTxTo tx active `withoutUTxO` utxoFromTx tx
          , utxoFromTx tx
          )
      | otherwise ->
          (active, fold snapshot.utxoToDecommit)
    Nothing ->
      (active, mempty)
 where
  active = settledUTxO version snapshot
