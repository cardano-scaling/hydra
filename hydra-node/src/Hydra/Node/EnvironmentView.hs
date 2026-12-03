module Hydra.Node.EnvironmentView where

import Hydra.Node.ActivationDelay (ActivationDelay)
import Hydra.Node.UnsyncedPeriod (UnsyncedPeriod)
import Hydra.Prelude
import Hydra.Tx.ContestationPeriod (ContestationPeriod)
import Hydra.Tx.DepositPeriod (DepositPeriod)
import Hydra.Tx.OnChainId (OnChainId)
import Hydra.Tx.Party (Party)

-- | Public environment information has no signing capability.
data EnvironmentView = EnvironmentView
  { party :: Party
  , otherParties :: [Party]
  , participants :: [OnChainId]
  , contestationPeriod :: ContestationPeriod
  , depositPeriod :: DepositPeriod
  , depositActivation :: ActivationDelay
  , unsyncedPeriod :: UnsyncedPeriod
  , configuredPeers :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- Keep the existing public wire layout, including its tag.
instance ToCBOR EnvironmentView where
  toCBOR EnvironmentView{party, otherParties, participants, contestationPeriod, depositPeriod, depositActivation, unsyncedPeriod, configuredPeers} =
    toCBOR ("Environment" :: Text)
      <> toCBOR party
      <> toCBOR otherParties
      <> toCBOR participants
      <> toCBOR contestationPeriod
      <> toCBOR depositPeriod
      <> toCBOR depositActivation
      <> toCBOR unsyncedPeriod
      <> toCBOR configuredPeers

instance FromCBOR EnvironmentView where
  fromCBOR =
    fromCBOR >>= \case
      ("Environment" :: Text) -> EnvironmentView <$> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR
      tag -> fail $ show tag <> " is not a proper CBOR-encoded Environment"
