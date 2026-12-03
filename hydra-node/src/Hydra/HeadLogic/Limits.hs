module Hydra.HeadLogic.Limits (SnapshotLimits, snapshotLimits, maximumSnapshotLimits, maxSnapshotOutputs, checkOutputCount) where

import Hydra.Prelude
import Hydra.Tx.Accumulator (AccumulatorTooLarge (..), maxAccumulatorSize)

newtype SnapshotLimits = SnapshotLimits Int
  deriving stock (Eq, Show)

snapshotLimits :: Int -> Maybe SnapshotLimits
snapshotLimits count
  | count >= 0 && count <= maxAccumulatorSize = Just $ SnapshotLimits count
  | otherwise = Nothing

maximumSnapshotLimits :: SnapshotLimits
maximumSnapshotLimits = SnapshotLimits maxAccumulatorSize

maxSnapshotOutputs :: SnapshotLimits -> Int
maxSnapshotOutputs (SnapshotLimits count) = count

checkOutputCount ::
  SnapshotLimits ->
  Int ->
  Either AccumulatorTooLarge ()
checkOutputCount limits count
  | count > limit = Left AccumulatorTooLarge{utxoCount = count, maxAllowed = limit}
  | otherwise = Right ()
 where
  limit = maxSnapshotOutputs limits
