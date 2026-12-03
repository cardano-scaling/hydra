module Hydra.Node.Environment (Environment (..), EnvironmentView, environmentView, mkHeadParameters) where

import Hydra.Prelude hiding (show)

import Data.Secret (Secret)
import Hydra.Node.ActivationDelay (ActivationDelay)
import Hydra.Node.EnvironmentView (EnvironmentView)
import Hydra.Node.EnvironmentView qualified as View
import Hydra.Node.UnsyncedPeriod (UnsyncedPeriod)
import Hydra.Tx.ContestationPeriod (ContestationPeriod)
import Hydra.Tx.Crypto (HydraKey, SigningKey)
import Hydra.Tx.DepositPeriod (DepositPeriod)
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.OnChainId (OnChainId)
import Hydra.Tx.Party (Party)
import Text.Show (Show (..))

data Environment = Environment
  { party :: Party
  -- ^ This is the p_i from the paper
  , -- XXX: In the long run we would not want to keep the signing key in memory,
    -- i.e. have an 'Effect' for signing or so.
    signingKey :: Secret (SigningKey HydraKey)
  , otherParties :: [Party]
  , -- XXX: Improve naming
    participants :: [OnChainId]
  , contestationPeriod :: ContestationPeriod
  , depositPeriod :: DepositPeriod
  , depositActivation :: ActivationDelay
  -- ^ Time a deposit must mature before it is considered active. Controls only
  -- the Inactive -> Active transition, independently of 'depositPeriod'.
  , unsyncedPeriod :: UnsyncedPeriod
  -- ^ Period of time after which we consider the node becoming unsynced with the chain.
  -- Beyond this period the node will refuse to process new transactions and signing snapshots.
  , configuredPeers :: Text
  -- ^ Configured peers for the network layer, used for comparison on etcd errors.
  }
  deriving stock (Generic, Eq)

-- Stock-derived 'Show' would attempt to 'show' the 'Secret'-wrapped
-- 'signingKey' field, which is a 'TypeError'. The hand-rolled instance
-- below simply omits it.
instance Show Environment where
  show Environment{party, otherParties, participants, contestationPeriod, depositPeriod, depositActivation, unsyncedPeriod, configuredPeers} =
    "Environment {party = "
      <> show party
      <> ", signingKey = <Secret>, otherParties = "
      <> show otherParties
      <> ", participants = "
      <> show participants
      <> ", contestationPeriod = "
      <> show contestationPeriod
      <> ", depositPeriod = "
      <> show depositPeriod
      <> ", depositActivation = "
      <> show depositActivation
      <> ", unsyncedPeriod = "
      <> show unsyncedPeriod
      <> ", configuredPeers = "
      <> show configuredPeers
      <> "}"

environmentView :: Environment -> EnvironmentView
environmentView Environment{party, otherParties, participants, contestationPeriod, depositPeriod, depositActivation, unsyncedPeriod, configuredPeers} =
  View.EnvironmentView{View.party = party, View.otherParties = otherParties, View.participants = participants, View.contestationPeriod = contestationPeriod, View.depositPeriod = depositPeriod, View.depositActivation = depositActivation, View.unsyncedPeriod = unsyncedPeriod, View.configuredPeers = configuredPeers}

-- | Make 'HeadParameters' that are consistent with the given 'Environment'.
mkHeadParameters :: Environment -> HeadParameters
mkHeadParameters Environment{party, otherParties, contestationPeriod, depositPeriod} =
  HeadParameters{contestationPeriod, depositPeriod, parties = party : otherParties}
