-- | Local deposit maturation time, independent of the on-chain deposit period.
module Hydra.Node.ActivationDelay (
  ActivationDelay,
  fromNominalDiffTime,
  toNominalDiffTime,
  seconds,
) where

import Hydra.Prelude
import Hydra.Tx.DepositPeriod qualified as DepositPeriod

newtype ActivationDelay = ActivationDelay NominalDiffTime
  deriving stock (Eq, Ord, Generic)
  deriving newtype (Show)

-- | Arbitrary time precision is valid; this delay is never stored in an L1 datum.
fromNominalDiffTime :: MonadFail m => NominalDiffTime -> m ActivationDelay
fromNominalDiffTime dt
  | dt < 0 = fail "deposit-activation must be non-negative"
  | otherwise = pure $ ActivationDelay dt

seconds :: Natural -> ActivationDelay
seconds = ActivationDelay . fromIntegral

toNominalDiffTime :: ActivationDelay -> NominalDiffTime
toNominalDiffTime (ActivationDelay dt) = dt

instance ToJSON ActivationDelay where
  toJSON = toJSON . toNominalDiffTime

instance FromJSON ActivationDelay where
  parseJSON value = parseJSON value >>= fromNominalDiffTime

-- Preserve the public environment's existing CBOR representation.
instance ToCBOR ActivationDelay where
  toCBOR = toCBOR . DepositPeriod.DepositPeriod . toNominalDiffTime

instance FromCBOR ActivationDelay where
  fromCBOR = fromCBOR >>= fromNominalDiffTime . DepositPeriod.toNominalDiffTime
