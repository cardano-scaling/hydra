{-# LANGUAGE UndecidableInstances #-}

-- | Admission of live snapshots is separate from historical snapshot decoding.
module Hydra.Tx.Snapshot.Admission (
  PendingAction (..),
  SnapshotAdmissionError (..),
  admitSnapshot,
  pendingActionFields,
) where

import Hydra.Prelude
import Hydra.Tx.Accumulator (AccumulatorTooLarge (..), maxAccumulatorSize, parseFromUTxO)
import Hydra.Tx.IsTx (IsTx (..), combinedUTxO)
import Hydra.Tx.Snapshot (Snapshot (..))

data PendingAction tx = NoPendingAction | PendingCommit (TxIdType tx) (UTxOType tx) | PendingDecommit (UTxOType tx)

data SnapshotAdmissionError = SnapshotCapacityExceeded AccumulatorTooLarge | InconsistentPendingAction | UnsupportedSnapshotOutputs
  deriving stock (Eq, Show)

admitSnapshot :: forall tx. IsTx tx => Snapshot tx -> Either SnapshotAdmissionError (Snapshot tx)
admitSnapshot raw@Snapshot{utxo, utxoToCommit, depositTxId, utxoToDecommit} = do
  -- Count source outputs before inspecting or constructing any commitment.
  forM_ [combinedUTxO utxo Nothing utxoToDecommit, combinedUTxO utxo utxoToCommit Nothing] $ \outputs -> do
    let count = length (outputsOfUTxO @tx outputs)
    when (count > maxAccumulatorSize) $ Left $ SnapshotCapacityExceeded $ AccumulatorTooLarge count maxAccumulatorSize
  pending <- case (utxoToCommit, depositTxId, utxoToDecommit) of
    (Nothing, Nothing, Nothing) -> Right NoPendingAction
    (Just committed, Just deposit, Nothing) -> Right $ PendingCommit deposit committed
    (Nothing, Nothing, Just decommitted) -> Right $ PendingDecommit decommitted
    (Nothing, Just{}, Nothing) -> Left InconsistentPendingAction
    (Nothing, Just{}, Just{}) -> Left InconsistentPendingAction
    (Just{}, Nothing, Nothing) -> Left InconsistentPendingAction
    (Just{}, Nothing, Just{}) -> Left InconsistentPendingAction
    (Just{}, Just{}, Just{}) -> Left InconsistentPendingAction
  -- Pending sets are signed separately; a union can hide their outputs under
  -- references already present in the active UTxO.
  traverse_ (maybe (Left UnsupportedSnapshotOutputs) Right . parseUTxOElement @tx) $
    concatMap (outputsOfUTxO @tx) $
      catMaybes [utxoToCommit, utxoToDecommit]
  accumulator <- maybe (Left UnsupportedSnapshotOutputs) Right $ parseFromUTxO @tx (combinedUTxO utxo Nothing utxoToDecommit)
  appliedAccumulator <- case pending of
    NoPendingAction -> pure accumulator
    PendingCommit{} -> maybe (Left UnsupportedSnapshotOutputs) Right $ parseFromUTxO @tx (combinedUTxO utxo utxoToCommit Nothing)
    PendingDecommit{} -> maybe (Left UnsupportedSnapshotOutputs) Right $ parseFromUTxO @tx (combinedUTxO utxo utxoToCommit Nothing)
  pure raw{accumulator, appliedAccumulator}

-- | Project the live operation into the historical wire fields.
pendingActionFields :: PendingAction tx -> (Maybe (UTxOType tx), Maybe (TxIdType tx), Maybe (UTxOType tx))
pendingActionFields = \case
  NoPendingAction -> (Nothing, Nothing, Nothing)
  PendingCommit deposit outputs -> (Just outputs, Just deposit, Nothing)
  PendingDecommit outputs -> (Nothing, Nothing, Just outputs)
