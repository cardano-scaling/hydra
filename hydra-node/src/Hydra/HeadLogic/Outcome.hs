{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE UndecidableInstances #-}

module Hydra.HeadLogic.Outcome where

import Data.Aeson (Value (..), defaultOptions, genericParseJSON)
import Data.Aeson.KeyMap qualified as KeyMap (
  insert,
  lookup,
  member,
 )
import Hydra.API.ServerOutput (
  ClientMessage,
  DecommitInvalidReason,
 )
import Hydra.Cardano.Api (Hash, PaymentKey)
import Hydra.Chain (PostChainTx)
import Hydra.Chain.ChainState (
  ChainPointType,
  ChainSlot,
  ChainStateType,
  IsChainState,
 )
import Hydra.HeadLogic.Deposit (withDefaultDepositSigners)
import Hydra.HeadLogic.Error (LogicError)
import Hydra.HeadLogic.State (FanoutMode (..))
import Hydra.Ledger (ValidationError)
import Hydra.Network (Host, ProtocolVersion, StallReason)
import Hydra.Network.Message (Message)
import Hydra.Node.State (Deposit, NodeState)
import Hydra.Prelude
import Hydra.Tx (
  HeadId,
  HeadParameters,
  HeadSeed,
  IsTx,
  Party,
  Snapshot,
  SnapshotNumber,
  SnapshotVersion,
  TxIdType,
  UTxOType,
 )
import Hydra.Tx.ContestationPeriod (ContestationPeriod)
import Hydra.Tx.Crypto (MultiSignature, Signature)
import Hydra.Tx.OnChainId (OnChainId)
import Hydra.UserValidation (PolicyFingerprint)

-- | Analogous to inputs, the pure head logic "core" can have effects emitted to
-- the "shell" layers and we distinguish the same: effects onto the client, the
-- network and the chain.
data Effect tx
  = -- | Effect to be handled by the "Hydra.API", results in sending this 'ClientMessage'.
    ClientEffect {clientMessage :: ClientMessage tx}
  | -- | Effect to be handled by a "Hydra.Network", results in a 'Hydra.Network.broadcast'.
    NetworkEffect {message :: Message tx}
  | -- | Effect to be handled by a "Hydra.Chain", results in a 'Hydra.Chain.postTx'.
    OnChainEffect {postChainTx :: PostChainTx tx}
  deriving stock (Generic)

deriving stock instance IsChainState tx => Eq (Effect tx)
deriving stock instance IsChainState tx => Show (Effect tx)
deriving anyclass instance IsChainState tx => ToJSON (Effect tx)

-- | Head state changed event. These events represent all the internal state
-- changes, get persisted and processed in an event sourcing manner.
data StateChanged tx
  = NetworkConnected
  | NetworkDisconnected
  | PeerConnected {peer :: Host}
  | PeerDisconnected {peer :: Host}
  | NetworkVersionMismatch
      { ourVersion :: ProtocolVersion
      , theirVersion :: Maybe ProtocolVersion
      }
  | NetworkClusterIDMismatch
      { clusterPeers :: Text
      , misconfiguredPeers :: Text
      }
  | NetworkBroadcastStalled {pendingBroadcasts :: Natural, stallReason :: StallReason}
  | NetworkBroadcastResumed
  | HeadOpened
      { parameters :: HeadParameters
      , chainState :: ChainStateType tx
      , headId :: HeadId
      , headSeed :: HeadSeed
      , parties :: [Party]
      }
  | HeadPolicyBound {headId :: HeadId, policyFingerprint :: PolicyFingerprint}
  | TransactionReceived {tx :: tx}
  | TransactionAppliedToLocalUTxO
      { headId :: HeadId
      , tx :: tx
      }
  | SnapshotRequestDecided {snapshotNumber :: SnapshotNumber}
  | SnapshotRequested
      { requestedSnapshot :: Snapshot tx
      , newLocalTxs :: Seq tx
      , newCurrentDepositTxId :: Maybe (TxIdType tx)
      }
  | PartySignedSnapshot {snapshotNumber :: SnapshotNumber, party :: Party, signature :: Signature (Snapshot tx)}
  | SnapshotConfirmed
      { headId :: HeadId
      , snapshot :: Maybe (Snapshot tx)
      -- ^ 'Nothing' on the normal signing path (snapshot already in 'seenSnapshot');
      -- 'Just' only for the side-load path where no preceding 'SnapshotRequested' exists.
      , signatures :: MultiSignature (Snapshot tx)
      }
  | DepositRecorded
      { chainState :: ChainStateType tx
      , headId :: HeadId
      , depositTxId :: TxIdType tx
      , deposited :: UTxOType tx
      , created :: UTCTime
      , deadline :: UTCTime
      , depositSigners :: Set (Hash PaymentKey)
      }
  | DepositActivated {depositTxId :: TxIdType tx, chainTime :: UTCTime, deposit :: Deposit tx}
  | DepositExpired {depositTxId :: TxIdType tx, chainTime :: UTCTime, deposit :: Deposit tx}
  | DepositRecovered
      { chainState :: ChainStateType tx
      , headId :: HeadId
      , depositTxId :: TxIdType tx
      , recovered :: UTxOType tx
      }
  | -- TODO: Rename to DepositApproved
    CommitApproved {headId :: HeadId, utxoToCommit :: UTxOType tx}
  | -- TODO: Rename to DepositFinalized
    CommitFinalized
      { chainState :: ChainStateType tx
      , headId :: HeadId
      , newVersion :: SnapshotVersion
      , depositTxId :: TxIdType tx
      }
  | DecommitRecorded {headId :: HeadId, decommitTx :: tx}
  | DecommitApproved {headId :: HeadId, decommitTxId :: TxIdType tx, utxoToDecommit :: UTxOType tx}
  | DecommitInvalid {headId :: HeadId, decommitTx :: tx, decommitInvalidReason :: DecommitInvalidReason tx}
  | DecommitFinalized
      { chainState :: ChainStateType tx
      , headId :: HeadId
      , distributedUTxO :: UTxOType tx
      , newVersion :: SnapshotVersion
      }
  | HeadClosed {headId :: HeadId, snapshotNumber :: SnapshotNumber, chainState :: ChainStateType tx, contestationDeadline :: UTCTime}
  | HeadContested {headId :: HeadId, chainState :: ChainStateType tx, contestationDeadline :: UTCTime, snapshotNumber :: SnapshotNumber}
  | HeadIsReadyToFanout {headId :: HeadId}
  | -- | This node initiated a full automatic fanout ('Fanout' command). It
    -- records pending work within Closed in 'AutoDrain' mode so that this
    -- node (the driver) auto-continues draining as chunks are observed. Other
    -- parties that merely observe the resulting partial fanout do NOT auto-drive
    -- (they go to 'AwaitingSelection'). No chain state change (client command).
    HeadFanoutInitiated
      { headId :: HeadId
      , remainingOutputs :: UTxOType tx
      }
  | -- | A user initiated or updated a selective partial fanout. From 'Closed'
    -- this records pending work within Closed with 'remainingOutputs' as the initial set;
    -- during pending or observed fanout it updates the active selection without
    -- changing phase. No chain state change (driven by a client command).
    HeadPartialFanoutSelected
      { headId :: HeadId
      , remainingOutputs :: UTxOType tx
      , selection :: UTxOType tx
      }
  | -- | Clear pending work within Closed when posting the initiating fanout
    -- transaction fails terminally before any output is distributed on chain.
    -- The lifecycle owner ignores this once it reaches PartialFanout.
    -- No chain state change.
    HeadFanoutReverted {headId :: HeadId}
  | HeadFannedOut {headId :: HeadId, finalizedOutputs :: UTxOType tx, chainState :: ChainStateType tx}
  | HeadPartialFannedOut
      { headId :: HeadId
      , distributedOutputs :: UTxOType tx
      -- ^ Locally matched outputs; the event records an observed partial fanout
      -- even when this set is empty.
      , remainingOutputs :: UTxOType tx
      , chainState :: ChainStateType tx
      , mode :: FanoutMode tx
      -- ^ The fanout mode to continue with after this step (drives whether the
      --   node auto-resumes draining or waits for the next 'PartialFanout').
      }
  | ChainRolledBack {chainState :: ChainStateType tx}
  | TickObserved {chainPoint :: ChainPointType tx, chainTime :: UTCTime}
  | IgnoredHeadInitializing
      { headId :: HeadId
      , contestationPeriod :: ContestationPeriod
      , parties :: [Party]
      , participants :: [OnChainId]
      }
  | TxInvalid {headId :: HeadId, utxo :: UTxOType tx, transaction :: tx, validationError :: ValidationError}
  | LocalStateCleared {headId :: HeadId, snapshotNumber :: SnapshotNumber}
  | Checkpoint {state :: NodeState tx}
  | NodeUnsynced {chainSlot :: ChainSlot, chainTime :: UTCTime, drift :: NominalDiffTime}
  | NodeSynced {chainSlot :: ChainSlot, chainTime :: UTCTime, drift :: NominalDiffTime}
  deriving stock (Generic)

deriving stock instance (IsChainState tx, IsTx tx, Eq (NodeState tx), Eq (ChainStateType tx)) => Eq (StateChanged tx)
deriving stock instance (IsChainState tx, IsTx tx, Show (NodeState tx), Show (ChainStateType tx)) => Show (StateChanged tx)
deriving anyclass instance (IsChainState tx, IsTx tx, ToJSON (ChainStateType tx)) => ToJSON (StateChanged tx)

-- | Decoded generically, except that a 'HeadPartialFannedOut' persisted before
-- the 'mode' field existed (event logs from an earlier node) is decoded with
-- 'mode' defaulting to 'AwaitingSelection'. That is the safe default: the node
-- waits for the next 'PartialFanout' rather than assuming an auto-drain, so a
-- node mid-fanout can still restart. Older 'DepositRecorded' events have no signer evidence.
instance forall tx. (IsChainState tx, IsTx tx, FromJSON (NodeState tx), FromJSON (ChainStateType tx)) => FromJSON (StateChanged tx) where
  parseJSON = genericParseJSON defaultOptions . withEventDefaults
   where
    withEventDefaults = \case
      Object o
        | Just (String "DepositRecorded") <- KeyMap.lookup "tag" o -> withDefaultDepositSigners (Object o)
        | Just (String "HeadPartialFannedOut") <- KeyMap.lookup "tag" o
        , not (KeyMap.member "mode" o) ->
            Object (KeyMap.insert "mode" (toJSON (AwaitingSelection :: FanoutMode tx)) o)
      v -> v

-- NOTE: This codec defines the event format persisted in the hydra.db events
-- table (see "Data.EventSource.SQLite"). Changing an encoding here breaks
-- decoding of existing databases and requires a schema migration.
instance IsChainState tx => ToCBOR (StateChanged tx) where
  toCBOR (DepositRecorded chain hid identifier outputs start end signers) =
    toCBOR (if null signers then "DepositRecorded" else "DepositRecordedWithSigners" :: Text)
      <> toCBOR chain
      <> toCBOR hid
      <> toCBOR identifier
      <> toCBOR outputs
      <> toCBOR start
      <> toCBOR end
      <> (if null signers then mempty else toCBOR signers)
  toCBOR event = genericToCBOR event

instance IsChainState tx => FromCBOR (StateChanged tx) where
  fromCBOR =
    fromCBOR >>= \case
      "DepositRecorded" -> DepositRecorded <$> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR <*> fromCBOR <*> pure mempty
      "DepositRecordedWithSigners" -> genericFromCBORWithTag "DepositRecorded"
      tag -> genericFromCBORWithTag tag

data Outcome tx
  = -- | Continue with the given state updates and side effects.
    Continue {stateChanges :: [StateChanged tx], effects :: [Effect tx]}
  | -- | Wait for some condition to be met with optional state updates.
    Wait {reason :: WaitReason tx, stateChanges :: [StateChanged tx]}
  | -- | Processing resulted in an error.
    Error {error :: LogicError tx}
  deriving stock (Generic)

deriving stock instance IsChainState tx => Eq (Outcome tx)
deriving stock instance IsChainState tx => Show (Outcome tx)
deriving anyclass instance IsChainState tx => ToJSON (Outcome tx)

noop :: Outcome tx
noop = Continue [] []

newState :: StateChanged tx -> Outcome tx
newState change = Continue [change] []

cause :: Effect tx -> Outcome tx
cause e = Continue [] [e]

data WaitReason tx
  = WaitOnNotApplicableTx {validationError :: ValidationError}
  | WaitOnSnapshotNumber {waitingForNumber :: SnapshotNumber}
  | WaitOnSnapshotVersion {waitingForVersion :: SnapshotVersion}
  | WaitOnSeenSnapshot
  | WaitOnTxs {waitingForTxIds :: [TxIdType tx]}
  | WaitOnContestationDeadline
  | WaitOnNotApplicableDecommitTx {notApplicableReason :: DecommitInvalidReason tx}
  | WaitOnUnresolvedCommit {commitUTxO :: UTxOType tx}
  | WaitOnUnresolvedDecommit {decommitTx :: tx}
  | WaitOnDepositObserved {depositTxId :: TxIdType tx}
  | WaitOnDepositActivation {depositTxId :: TxIdType tx}
  | WaitOnNodeInSync {currentSlot :: ChainSlot}
  deriving stock (Generic)

deriving stock instance IsTx tx => Eq (WaitReason tx)
deriving stock instance IsTx tx => Show (WaitReason tx)
deriving anyclass instance IsTx tx => ToJSON (WaitReason tx)

-- | Extract the 'HeadId' from a 'StateChanged' event, if the event carries one.
-- Events that do not carry a 'HeadId' always pass through 'aggregateNodeState' unchanged.
eventHeadId :: StateChanged tx -> Maybe HeadId
eventHeadId = \case
  HeadOpened{headId} -> Just headId
  HeadPolicyBound{headId} -> Just headId
  TransactionAppliedToLocalUTxO{headId} -> Just headId
  SnapshotConfirmed{headId} -> Just headId
  LocalStateCleared{headId} -> Just headId
  DepositRecorded{headId} -> Just headId
  DepositRecovered{} -> Nothing
  CommitApproved{headId} -> Just headId
  CommitFinalized{headId} -> Just headId
  DecommitRecorded{headId} -> Just headId
  DecommitApproved{headId} -> Just headId
  DecommitInvalid{headId} -> Just headId
  DecommitFinalized{headId} -> Just headId
  HeadIsReadyToFanout{headId} -> Just headId
  HeadClosed{headId} -> Just headId
  HeadContested{headId} -> Just headId
  HeadFannedOut{headId} -> Just headId
  TxInvalid{headId} -> Just headId
  HeadPartialFannedOut{headId} -> Just headId
  HeadFanoutInitiated{headId} -> Just headId
  HeadPartialFanoutSelected{headId} -> Just headId
  HeadFanoutReverted{headId} -> Just headId
  -- The headId in IgnoredHeadInitializing is the OTHER head's id (not ours),
  -- so it must not be used to filter against the current head state.
  IgnoredHeadInitializing{} -> Nothing
  TransactionReceived{} -> Nothing
  SnapshotRequestDecided{} -> Nothing
  SnapshotRequested{} -> Nothing
  PartySignedSnapshot{} -> Nothing
  DepositActivated{} -> Nothing
  DepositExpired{} -> Nothing
  ChainRolledBack{} -> Nothing
  TickObserved{} -> Nothing
  NetworkDisconnected -> Nothing
  NetworkConnected -> Nothing
  PeerConnected{} -> Nothing
  PeerDisconnected{} -> Nothing
  NetworkVersionMismatch{} -> Nothing
  NetworkClusterIDMismatch{} -> Nothing
  NetworkBroadcastStalled{} -> Nothing
  NetworkBroadcastResumed -> Nothing
  Checkpoint{} -> Nothing
  NodeUnsynced{} -> Nothing
  NodeSynced{} -> Nothing
