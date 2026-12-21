{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Hydra.HeadLogic.State where

import Data.Aeson (object, withObject, (.:), (.=))
import Data.Map.Strict qualified as Map (Map)
import Hydra.Chain.ChainState (ChainSlot, IsChainState (..))
import Hydra.HeadLogic.Snapshot.Cached (CachedSnapshot, cacheSnapshot)
import Hydra.HeadLogic.Snapshot.Cached qualified as Cached
import Hydra.Prelude
import Hydra.Tx (
  HeadId,
  HeadParameters,
  HeadSeed,
  IsTx (..),
  Party,
 )
import Hydra.Tx.Crypto (Signature)
import Hydra.Tx.Snapshot (
  ConfirmedSnapshot,
  Snapshot (..),
  SnapshotNumber,
  SnapshotVersion,
 )

-- | The main state of the Hydra protocol state machine. It holds both, the
-- overall protocol state, but also the off-chain 'CoordinatedHeadState'.
--
-- Each of the sub-types (OpenState, etc.) contain a black-box
-- 'chainState' corresponding to the 'ChainEvent' that has been observed leading
-- to the state.
--
-- Note that rollbacks are currently not fully handled in the head logic and
-- only this internal chain state gets replaced with the "rolled back to"
-- version.
--
-- Checkpoints persist this state, including a completed Head's identity.
data HeadState tx
  = Idle (IdleState tx)
  | Open (OpenState tx)
  | Closed (ClosedState tx)
  | FanoutProgress (PartialFanoutState tx)
  | Finalized (FinalizedState tx)
  deriving stock (Generic)

deriving stock instance (IsTx tx, Eq (ChainStateType tx)) => Eq (HeadState tx)
deriving stock instance (IsTx tx, Show (ChainStateType tx)) => Show (HeadState tx)
deriving anyclass instance (IsTx tx, ToJSON (ChainStateType tx)) => ToJSON (HeadState tx)
deriving anyclass instance (IsTx tx, FromJSON (ChainStateType tx)) => FromJSON (HeadState tx)

instance IsChainState tx => ToCBOR (HeadState tx) where
  toCBOR = genericToCBOR

instance IsChainState tx => FromCBOR (HeadState tx) where
  fromCBOR = genericFromCBOR

-- | Get the chain state in any 'HeadState'.
getChainState :: HeadState tx -> ChainStateType tx
getChainState = \case
  Idle IdleState{chainState} -> chainState
  Open OpenState{chainState} -> chainState
  Closed ClosedState{chainState} -> chainState
  FanoutProgress PartialFanoutState{chainState} -> chainState
  Finalized FinalizedState{chainState} -> chainState

-- | Get the head parameters in any 'HeadState'.
getHeadParameters :: HeadState tx -> Maybe HeadParameters
getHeadParameters = \case
  Idle _ -> Nothing
  Open OpenState{parameters} -> Just parameters
  Closed ClosedState{parameters} -> Just parameters
  FanoutProgress PartialFanoutState{parameters} -> Just parameters
  Finalized{} -> Nothing

-- | Get the head parameters in any 'HeadState'.
getOpenStateConfirmedSnapshot :: HeadState tx -> Maybe (ConfirmedSnapshot tx)
getOpenStateConfirmedSnapshot = \case
  Idle _ -> Nothing
  Open OpenState{coordinatedHeadState = CoordinatedHeadState{confirmedSnapshot}} ->
    Just confirmedSnapshot
  Closed ClosedState{} -> Nothing
  FanoutProgress PartialFanoutState{} -> Nothing
  Finalized{} -> Nothing

-- ** Idle

-- | An 'Idle' head only having a chain state with things seen on chain so far.
newtype IdleState tx = IdleState {chainState :: ChainStateType tx}
  deriving stock (Generic)

deriving stock instance Eq (ChainStateType tx) => Eq (IdleState tx)
deriving stock instance Show (ChainStateType tx) => Show (IdleState tx)
deriving anyclass instance ToJSON (ChainStateType tx) => ToJSON (IdleState tx)
deriving anyclass instance FromJSON (ChainStateType tx) => FromJSON (IdleState tx)

instance IsChainState tx => ToCBOR (IdleState tx) where
  toCBOR = genericToCBOR

instance IsChainState tx => FromCBOR (IdleState tx) where
  fromCBOR = genericFromCBOR

-- | Terminal identity and chain position of a completed Head.
data FinalizedState tx = FinalizedState
  { headId :: HeadId
  , chainState :: ChainStateType tx
  }
  deriving stock (Generic)

deriving stock instance Eq (ChainStateType tx) => Eq (FinalizedState tx)
deriving stock instance Show (ChainStateType tx) => Show (FinalizedState tx)
deriving anyclass instance ToJSON (ChainStateType tx) => ToJSON (FinalizedState tx)
deriving anyclass instance FromJSON (ChainStateType tx) => FromJSON (FinalizedState tx)

instance IsChainState tx => ToCBOR (FinalizedState tx) where
  toCBOR = genericToCBOR

instance IsChainState tx => FromCBOR (FinalizedState tx) where
  fromCBOR = genericFromCBOR

-- | Opening creates a new Head. A completed identity cannot be reused.
canOpenHead :: HeadState tx -> HeadId -> Bool
canOpenHead st newHeadId = case st of
  Idle{} -> True
  Finalized FinalizedState{headId} -> newHeadId /= headId
  Open{} -> False
  Closed{} -> False
  FanoutProgress{} -> False

-- ** Open

-- | An 'Open' head with a 'CoordinatedHeadState' tracking off-chain
-- transactions.
data OpenState tx = OpenState
  { parameters :: HeadParameters
  , coordinatedHeadState :: CoordinatedHeadState tx
  , chainState :: ChainStateType tx
  , headId :: HeadId
  , headSeed :: HeadSeed
  }
  deriving stock (Generic)

deriving stock instance (IsTx tx, Eq (ChainStateType tx)) => Eq (OpenState tx)
deriving stock instance (IsTx tx, Show (ChainStateType tx)) => Show (OpenState tx)
deriving anyclass instance (IsTx tx, ToJSON (ChainStateType tx)) => ToJSON (OpenState tx)
deriving anyclass instance (IsTx tx, FromJSON (ChainStateType tx)) => FromJSON (OpenState tx)

instance IsChainState tx => ToCBOR (OpenState tx) where
  toCBOR = genericToCBOR

instance IsChainState tx => FromCBOR (OpenState tx) where
  fromCBOR = genericFromCBOR

-- | Off-chain state of the Coordinated Head protocol.
data CoordinatedHeadState tx = CoordinatedHeadState
  { localUTxO :: UTxOType tx
  -- ^ The latest UTxO resulting from applying 'localTxs' to
  -- 'confirmedSnapshot'. Spec: L̂
  , localTxs :: Seq tx
  -- ^ Sequence of transactions applied locally and pending inclusion in a
  -- snapshot. Ordering is important as transactions are added in order of
  -- application. Spec: T̂
  , allTxs :: !(Map.Map (TxIdType tx) tx)
  -- ^ Transactions seen by this node and not yet included as ordinary
  -- transactions in a snapshot. An invalid transaction is dropped when its
  -- retries expire, unless the pending snapshot request names it. Also
  -- retains a candidate decommit until confirmation promotes it into
  -- 'decommitTx'. Spec: Tall
  , confirmedSnapshot :: ConfirmedSnapshot tx
  -- ^ The latest confirmed snapshot. Spec: S̅
  , seenSnapshot :: SeenSnapshot tx
  -- ^ Last seen snapshot and signatures accumulator. Spec: Û, ŝ and Σ̂
  , currentDepositTxId :: Maybe (TxIdType tx)
  -- ^ Current/next deposit to incrementally commit. Spec: Uα
  -- TODO: update in spec: Uα -> tx^#α
  , decommitTx :: Maybe tx
  -- ^ Pending decommit transaction. Spec: txω
  , version :: SnapshotVersion
  -- ^ Last open state version as observed on chain. Spec: ̂v
  , finalizedCommit :: Maybe (FinalizedSnapshot tx)
  -- ^ The last snapshot whose increment settled on chain, see 'FinalizedSnapshot'.
  , finalizedDecommit :: Maybe (FinalizedSnapshot tx)
  -- ^ The last snapshot whose decrement settled on chain, see 'FinalizedSnapshot'.
  }
  deriving stock (Generic)

deriving stock instance IsTx tx => Eq (CoordinatedHeadState tx)
deriving stock instance IsTx tx => Show (CoordinatedHeadState tx)
deriving anyclass instance IsTx tx => ToJSON (CoordinatedHeadState tx)
deriving anyclass instance IsTx tx => FromJSON (CoordinatedHeadState tx)

instance IsTx tx => ToCBOR (CoordinatedHeadState tx) where
  toCBOR = genericToCBOR

instance IsTx tx => FromCBOR (CoordinatedHeadState tx) where
  fromCBOR = genericFromCBOR

-- | Data structure to help in tracking whether we have seen or requested a
-- ReqSn already and if seen, the signatures we collected already.
data SeenSnapshot tx
  = -- | Never saw a ReqSn.
    NoSeenSnapshot
  | -- | No snapshot in flight with last seen snapshot number as given.
    LastSeenSnapshot {lastSeen :: SnapshotNumber}
  | -- | ReqSn was sent out and it should be considered already in flight.
    RequestedSnapshot
      { lastSeen :: SnapshotNumber
      , requested :: SnapshotNumber
      }
  | -- | Retain requested payloads while waiting for a leader's retransmission.
    AwaitingSnapshotTransactions
      { lastSeen :: SnapshotNumber
      , requested :: SnapshotNumber
      , transactionIds :: [TxIdType tx]
      }
  | -- | ReqSn for given snapshot was received.
    SeenSnapshot
      { cachedSnapshot :: CachedSnapshot tx
      -- ^ The snapshot and its lazy signing bytes, shared with its live owner.
      , signatories :: Map Party (Signature (Snapshot tx))
      -- ^ Collected signatures so far.
      }
  deriving stock (Generic)

deriving stock instance IsTx tx => Eq (SeenSnapshot tx)
deriving stock instance IsTx tx => Show (SeenSnapshot tx)

-- Manual instances preserve the snapshot's JSON format and omit its derived
-- signing bytes. Decoding reconstructs the lazy cache.
instance IsTx tx => ToJSON (SeenSnapshot tx) where
  toJSON = \case
    NoSeenSnapshot ->
      object ["tag" .= ("NoSeenSnapshot" :: Text)]
    LastSeenSnapshot{lastSeen} ->
      object ["tag" .= ("LastSeenSnapshot" :: Text), "lastSeen" .= lastSeen]
    RequestedSnapshot{lastSeen, requested} ->
      object
        [ "tag" .= ("RequestedSnapshot" :: Text)
        , "lastSeen" .= lastSeen
        , "requested" .= requested
        ]
    AwaitingSnapshotTransactions{lastSeen, requested, transactionIds} ->
      object ["tag" .= ("AwaitingSnapshotTransactions" :: Text), "lastSeen" .= lastSeen, "requested" .= requested, "transactionIds" .= transactionIds]
    SeenSnapshot{cachedSnapshot, signatories} ->
      object
        [ "tag" .= ("SeenSnapshot" :: Text)
        , "snapshot" .= Cached.snapshot cachedSnapshot
        , "signatories" .= signatories
        ]

instance IsTx tx => FromJSON (SeenSnapshot tx) where
  parseJSON = withObject "SeenSnapshot" $ \obj -> do
    tag :: Text <- obj .: "tag"
    case tag of
      "NoSeenSnapshot" -> pure NoSeenSnapshot
      "LastSeenSnapshot" -> LastSeenSnapshot <$> obj .: "lastSeen"
      "RequestedSnapshot" ->
        RequestedSnapshot
          <$> obj .: "lastSeen"
          <*> obj .: "requested"
      "AwaitingSnapshotTransactions" -> AwaitingSnapshotTransactions <$> obj .: "lastSeen" <*> obj .: "requested" <*> obj .: "transactionIds"
      "SeenSnapshot" -> do
        snapshot <- obj .: "snapshot"
        signatories <- obj .: "signatories"
        pure $ mkSeenSnapshot snapshot signatories
      other -> fail $ "unknown SeenSnapshot tag: " <> toString other

-- Preserve the snapshot's CBOR format and omit its derived signing bytes, as
-- in the JSON instances above.
instance IsTx tx => ToCBOR (SeenSnapshot tx) where
  toCBOR = \case
    NoSeenSnapshot ->
      toCBOR ("NoSeenSnapshot" :: Text)
    LastSeenSnapshot{lastSeen} ->
      toCBOR ("LastSeenSnapshot" :: Text) <> toCBOR lastSeen
    RequestedSnapshot{lastSeen, requested} ->
      toCBOR ("RequestedSnapshot" :: Text) <> toCBOR lastSeen <> toCBOR requested
    AwaitingSnapshotTransactions{lastSeen, requested, transactionIds} ->
      toCBOR ("AwaitingSnapshotTransactions" :: Text) <> toCBOR lastSeen <> toCBOR requested <> toCBOR transactionIds
    SeenSnapshot{cachedSnapshot, signatories} ->
      toCBOR ("SeenSnapshot" :: Text) <> toCBOR (Cached.snapshot cachedSnapshot) <> toCBOR signatories

instance IsTx tx => FromCBOR (SeenSnapshot tx) where
  fromCBOR =
    fromCBOR >>= \case
      ("NoSeenSnapshot" :: Text) -> pure NoSeenSnapshot
      "LastSeenSnapshot" -> LastSeenSnapshot <$> fromCBOR
      "RequestedSnapshot" -> RequestedSnapshot <$> fromCBOR <*> fromCBOR
      "AwaitingSnapshotTransactions" -> AwaitingSnapshotTransactions <$> fromCBOR <*> fromCBOR <*> fromCBOR
      "SeenSnapshot" -> mkSeenSnapshot <$> fromCBOR <*> fromCBOR
      tag -> fail $ show tag <> " is not a proper CBOR-encoded SeenSnapshot"

-- | Retain a snapshot with its signatures and a fresh lazy signing cache.
mkSeenSnapshot ::
  IsTx tx =>
  Snapshot tx ->
  Map Party (Signature (Snapshot tx)) ->
  SeenSnapshot tx
mkSeenSnapshot snapshot signatories =
  SeenSnapshot{cachedSnapshot = cacheSnapshot snapshot, signatories}

-- | Get the last seen snapshot number given a 'SeenSnapshot'.
seenSnapshotNumber :: SeenSnapshot tx -> SnapshotNumber
seenSnapshotNumber = \case
  NoSeenSnapshot -> 0
  LastSeenSnapshot{lastSeen} -> lastSeen
  RequestedSnapshot{lastSeen} -> lastSeen
  AwaitingSnapshotTransactions{lastSeen} -> lastSeen
  SeenSnapshot{cachedSnapshot = (Cached.snapshot -> Snapshot{number})} -> number

-- | Whether a snapshot is currently in-flight (requested or being signed).
snapshotInFlight :: SeenSnapshot tx -> Bool
snapshotInFlight = \case
  NoSeenSnapshot -> False
  LastSeenSnapshot{} -> False
  RequestedSnapshot{} -> True
  AwaitingSnapshotTransactions{} -> True
  SeenSnapshot{} -> True

-- | Whether AckSns are currently being collected for a snapshot.
-- Unlike 'snapshotInFlight', returns False for 'RequestedSnapshot' — a
-- snapshot sent but not yet echoed is stale once the version bumps and should
-- not block a fresh request with the new version.
isCollectingAcks :: SeenSnapshot tx -> Bool
isCollectingAcks = \case
  SeenSnapshot{} -> True
  _ -> False

-- ** Closed

-- | An 'Closed' head with an current candidate 'ConfirmedSnapshot', which may
-- be contested before the 'contestationDeadline'.
data ClosedState tx = ClosedState
  { parameters :: HeadParameters
  , confirmedSnapshot :: ConfirmedSnapshot tx
  , contestationDeadline :: UTCTime
  , readyToFanoutSent :: Bool
  -- ^ Tracks whether we have informed clients already about being
  -- 'ReadyToFanout'.
  , chainState :: ChainStateType tx
  , headId :: HeadId
  , headSeed :: HeadSeed
  , version :: SnapshotVersion
  , unconfirmedSnapshot :: Maybe (Snapshot tx)
  -- ^ The snapshot this node signed but had not seen confirmed when the head
  -- closed. A close or contest carrying its full multisignature confirms it,
  -- see 'Hydra.HeadLogic.Rules.Chain.Lifecycle.onClosedChainContestTx'.
  }
  deriving stock (Generic)

deriving stock instance (IsTx tx, Eq (ChainStateType tx)) => Eq (ClosedState tx)
deriving stock instance (IsTx tx, Show (ChainStateType tx)) => Show (ClosedState tx)
deriving anyclass instance (IsTx tx, ToJSON (ChainStateType tx)) => ToJSON (ClosedState tx)
deriving anyclass instance (IsTx tx, FromJSON (ChainStateType tx)) => FromJSON (ClosedState tx)

instance IsChainState tx => ToCBOR (ClosedState tx) where
  toCBOR = genericToCBOR

instance IsChainState tx => FromCBOR (ClosedState tx) where
  fromCBOR = genericFromCBOR

-- ** PartialFanout

-- Terminology note: the selective-fanout feature spans several near-synonymous
-- names; they map as follows:
--
--   * PartialFanout          — the client input (a user-selected subset to fan out)
--   * HeadPartiallyFannedOut — the server output reporting one observed step
--   * FanningOut             — the client-visible HeadStatus
--   * FanoutProgress         — this off-chain HeadState constructor (and the
--                              matching on-chain head datum), holding a PartialFanoutState
--   * FanoutMode             — how the next step is chosen while in FanoutProgress

-- | How the node decides which UTxOs to distribute in the next fanout step
-- while the head is in 'FanoutProgress'.
data FanoutMode tx
  = -- | Entered only via the 'Fanout' client command: drain the whole remaining
    -- set automatically, dynamically chunked, ending in the final fanout.
    AutoDrain
  | -- | Manual mode: keep distributing this (content-tracked) user selection,
    -- dynamically chunked, until it is exhausted.
    DistributingSelection (UTxOType tx)
  | -- | Manual mode: the previous selection has been fully distributed. Wait for
    -- the next 'PartialFanout' command; do not auto-drain.
    AwaitingSelection
  deriving stock (Generic)

deriving stock instance IsTx tx => Eq (FanoutMode tx)
deriving stock instance IsTx tx => Show (FanoutMode tx)
deriving anyclass instance IsTx tx => ToJSON (FanoutMode tx)
deriving anyclass instance IsTx tx => FromJSON (FanoutMode tx)

instance IsTx tx => ToCBOR (FanoutMode tx) where
  toCBOR = genericToCBOR

instance IsTx tx => FromCBOR (FanoutMode tx) where
  fromCBOR = genericFromCBOR

-- | The observed on-chain datum, independent of which distributed outputs
-- match the local snapshot. Only an observation advances this phase.
data OnChainFanoutDatum = DatumClosed | DatumFanoutProgress
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

instance ToCBOR OnChainFanoutDatum where
  toCBOR = genericToCBOR

instance FromCBOR OnChainFanoutDatum where
  fromCBOR = genericFromCBOR

-- | Persisted bookkeeping for a pending request or observed partial fanout.
data PartialFanoutState tx = PartialFanoutState
  { parameters :: HeadParameters
  , confirmedSnapshot :: ConfirmedSnapshot tx
  , contestationDeadline :: UTCTime
  , chainState :: ChainStateType tx
  , headId :: HeadId
  , headSeed :: HeadSeed
  , version :: SnapshotVersion
  , remainingOutputs :: UTxOType tx
  -- ^ UTxO still to be fanned out (tracked by content, via set difference).
  , distributedOutputs :: UTxOType tx
  -- ^ Accumulates distributed outputs matched against the local snapshot,
  --   used in 'HeadFannedOut'. This can stay empty after a chain observation.
  , mode :: FanoutMode tx
  -- ^ Drives the chunk source for the next step (see 'FanoutMode').
  , fanoutDatum :: OnChainFanoutDatum
  -- ^ Determines the next transaction kind and whether a request can be cancelled.
  , readyToFanoutSent :: Bool
  -- ^ Retains the Closed notification state while a local request is pending.
  , unconfirmedSnapshot :: Maybe (Snapshot tx)
  -- ^ A pending request must still adopt a candidate from a later contest.
  }
  deriving stock (Generic)

deriving stock instance (IsTx tx, Eq (ChainStateType tx)) => Eq (PartialFanoutState tx)
deriving stock instance (IsTx tx, Show (ChainStateType tx)) => Show (PartialFanoutState tx)
deriving anyclass instance (IsTx tx, ToJSON (ChainStateType tx)) => ToJSON (PartialFanoutState tx)
deriving anyclass instance (IsTx tx, FromJSON (ChainStateType tx)) => FromJSON (PartialFanoutState tx)

instance IsChainState tx => ToCBOR (PartialFanoutState tx) where
  toCBOR = genericToCBOR

instance IsChainState tx => FromCBOR (PartialFanoutState tx) where
  fromCBOR = genericFromCBOR

-- | A snapshot whose settlement transaction (the increment of its commit, or
-- the decrement of its decommit) was observed on chain, retained when the
-- settlement is applied ('CommitFinalized'\/'DecommitFinalized') so it can be
-- re-posted if a rollback later erases it. The signed snapshot must be kept
-- here because 'confirmedSnapshot' may advance past it, and only this snapshot
-- can settle its commit\/decommit on-chain. Kept until overwritten by the next
-- settlement of the same kind; 'observedAtSlot' makes stale entries inert
-- (re-post only when a rollback reaches strictly before it).
data FinalizedSnapshot tx = FinalizedSnapshot
  { snapshot :: ConfirmedSnapshot tx
  , observedAtSlot :: ChainSlot
  }
  deriving stock (Generic)

deriving stock instance IsTx tx => Eq (FinalizedSnapshot tx)
deriving stock instance IsTx tx => Show (FinalizedSnapshot tx)
deriving anyclass instance IsTx tx => ToJSON (FinalizedSnapshot tx)
deriving anyclass instance IsTx tx => FromJSON (FinalizedSnapshot tx)

instance IsTx tx => ToCBOR (FinalizedSnapshot tx) where
  toCBOR = genericToCBOR

instance IsTx tx => FromCBOR (FinalizedSnapshot tx) where
  fromCBOR = genericFromCBOR

-- | Extract the 'HeadId' from the current 'HeadState', if any.
headIdOf :: HeadState tx -> Maybe HeadId
headIdOf = \case
  Idle _ -> Nothing
  Open OpenState{headId} -> Just headId
  Closed ClosedState{headId} -> Just headId
  FanoutProgress PartialFanoutState{headId} -> Just headId
  Finalized FinalizedState{headId} -> Just headId
