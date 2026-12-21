{-# LANGUAGE UndecidableInstances #-}

-- | A snapshot paired with its lazy canonical signing bytes and the lazy set of
-- its transaction identifiers.
module Hydra.HeadLogic.Snapshot.Cached (
  CachedSnapshot,
  cacheSnapshot,
  snapshot,
  signingBytes,
  confirmsTransaction,
) where

import Data.Set qualified as Set
import Hydra.HeadLogic.Cardano (snapshotSigningBytes)
import Hydra.Prelude
import Hydra.Tx (IsTx, TxIdType, txId)
import Hydra.Tx.Snapshot (Snapshot (..))
import Text.Show (Show (showsPrec), showParen, showString)

-- The constructor is private and the accessors are ordinary functions, so the
-- snapshot and its derived values cannot be replaced independently.
data CachedSnapshot tx = CachedSnapshot (Snapshot tx) ~ByteString ~(Set (TxIdType tx))

-- | The derived values follow from the snapshot, so comparing it is enough.
instance IsTx tx => Eq (CachedSnapshot tx) where
  CachedSnapshot a _ _ == CachedSnapshot b _ _ = a == b

instance IsTx tx => Show (CachedSnapshot tx) where
  showsPrec d (CachedSnapshot value _ _) =
    showParen (d > 10) $ showString "cacheSnapshot " . showsPrec 11 value

-- | Derive the signing bytes and the identifiers once, when first demanded. The
-- cache stays lazy under StrictData so replay does not compute unused
-- accumulator commitments.
cacheSnapshot :: IsTx tx => Snapshot tx -> CachedSnapshot tx
cacheSnapshot value = CachedSnapshot value (snapshotSigningBytes value) (Set.fromList $ txId <$> confirmed value)

snapshot :: CachedSnapshot tx -> Snapshot tx
snapshot (CachedSnapshot value _ _) = value

signingBytes :: CachedSnapshot tx -> ByteString
signingBytes (CachedSnapshot _ bytes _) = bytes

-- | Whether the snapshot includes the transaction as an ordinary transaction.
confirmsTransaction :: IsTx tx => CachedSnapshot tx -> TxIdType tx -> Bool
confirmsTransaction (CachedSnapshot _ _ ids) = (`Set.member` ids)
