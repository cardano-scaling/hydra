{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | This module organises the state transitions in snapshots and defines the
-- state updates.
module Hydra.HeadLogic.State.Coordinated.Snapshots.State where

import Crem.BaseMachine (
  InitialState (InitialState),
  withInitialState,
 )
import Data.Map.Strict qualified as Map (insert)
import Data.Set qualified as Set
import Hydra.Chain.ChainState (ChainSlot)
import Hydra.HeadLogic.Outcome (StateChanged (..))
import Hydra.HeadLogic.Snapshot.Cached qualified as Cached
import Hydra.HeadLogic.Snapshot.Candidate (Candidate (..))
import Hydra.HeadLogic.Snapshot.Settlement (
  retainConfirmedSettlement,
 )
import Hydra.HeadLogic.State (
  FinalizedSnapshot,
  SeenSnapshot (..),
  seenSnapshotNumber,
 )
import Hydra.HeadLogic.State.Coordinated.Snapshots.Topology (
  SnapshotPhase (..),
 )
import Hydra.HeadLogic.State.Types (
  SnapshotState,
  TransactionUpdate (..),
 )
import Hydra.HeadLogic.State.Types qualified as Port (
  SnapshotState (
    SnapshotState,
    chainSlot,
    confirmed,
    finalizedCommit,
    finalizedDecommit,
    seen,
    version
  ),
 )
import Hydra.Prelude hiding (State, state)
import Hydra.Tx (HeadId, IsTx, TxIdType)
import Hydra.Tx.Crypto (
  HydraKey,
  MultiSignature,
  Signature,
  VerificationKey,
 )
import Hydra.Tx.Party (Party)
import Hydra.Tx.Snapshot (
  ConfirmedSnapshot (..),
  Snapshot (..),
  SnapshotNumber,
  SnapshotVersion,
 )

-- | Every snapshot phase has this information.
data Context tx = Context
  { version :: SnapshotVersion
  , chainSlot :: ChainSlot
  , confirmed :: ConfirmedSnapshot tx
  , finalizedCommit :: Maybe (FinalizedSnapshot tx)
  , finalizedDecommit :: Maybe (FinalizedSnapshot tx)
  }

-- | Other snapshot phases have different information they need.
data State tx phase where
  Idle ::
    Context tx ->
    Maybe SnapshotNumber ->
    State tx 'AwaitingRequest
  Requested ::
    Context tx ->
    SnapshotNumber ->
    SnapshotNumber ->
    State tx 'RequestSent
  Awaiting ::
    Context tx ->
    SnapshotNumber ->
    SnapshotNumber ->
    [TxIdType tx] ->
    State tx 'RequestSent
  Collecting ::
    Context tx ->
    Candidate tx ->
    Map Party (Signature (Snapshot tx)) ->
    State tx 'CollectingSignatures

data Update tx phase = Update (State tx phase) (TransactionUpdate tx) [StateChanged tx]

-- | Carry the owner's state through composition. Its candidate, including lazy
-- canonical bytes, is shared with the continuation rather than restored again.
data SnapshotOutput tx = SnapshotOutput
  { snapshots :: InitialState (State tx)
  , transactionUpdate :: TransactionUpdate tx
  , events :: [StateChanged tx]
  , refusal :: Maybe Text
  }

statePhase :: State tx phase -> SnapshotPhase
statePhase = \case
  Idle{} -> AwaitingRequest
  Requested{} -> RequestSent
  Awaiting{} -> RequestSent
  Collecting{} -> CollectingSignatures

restore ::
  [VerificationKey HydraKey] ->
  SnapshotState tx ->
  InitialState (State tx)
restore parties Port.SnapshotState{..} =
  let context = Context{..}
   in case seen of
        NoSeenSnapshot ->
          InitialState $ Idle context Nothing
        LastSeenSnapshot number ->
          InitialState $ Idle context (Just number)
        RequestedSnapshot lastSeen requested ->
          InitialState $ Requested context lastSeen requested
        AwaitingSnapshotTransactions lastSeen requested ids ->
          InitialState $ Awaiting context lastSeen requested ids
        SeenSnapshot{cachedSnapshot, signatories} ->
          -- This trusted cache belongs to the retained snapshot. Sharing it
          -- through restoration and projection avoids encoding on every AckSn.
          InitialState $ Collecting context (Candidate cachedSnapshot parties) signatories

issue ::
  IsTx tx =>
  [VerificationKey HydraKey] ->
  Snapshot tx ->
  Candidate tx
issue parties snapshot = Candidate (Cached.cacheSnapshot snapshot) parties

request ::
  State tx from ->
  SnapshotNumber ->
  Update tx 'RequestSent
request state number =
  Update
    (Requested (contextOf state) (seenSnapshotNumber (view state).seen) number)
    TransactionsUnchanged
    [SnapshotRequestDecided number]

awaitTransactions :: IsTx tx => State tx from -> SnapshotNumber -> [TxIdType tx] -> Update tx 'RequestSent
awaitTransactions state number ids =
  Update
    (Awaiting (contextOf state) (seenSnapshotNumber (view state).seen) number ids)
    released
    [SnapshotTransactionsRequested number ids]
 where
  -- A replaced request no longer pins the bodies only the old one named.
  released = case state of
    Awaiting _ _ _ retained
      | let unrequested = Set.fromList retained Set.\\ Set.fromList ids
      , not (Set.null unrequested) ->
          ReleaseTransactions unrequested
    _ -> TransactionsUnchanged

accept ::
  IsTx tx =>
  [VerificationKey HydraKey] ->
  State tx from ->
  Snapshot tx ->
  Seq tx ->
  Maybe (TxIdType tx) ->
  Update tx 'CollectingSignatures
accept parties state snapshot txs deposit =
  Update
    (Collecting (contextOf state) (issue parties snapshot) mempty)
    (RebuildFromSnapshot snapshot txs deposit)
    [SnapshotRequested snapshot txs deposit]

recordSignature ::
  State tx 'CollectingSignatures ->
  SnapshotNumber ->
  Party ->
  Signature (Snapshot tx) ->
  Update tx 'CollectingSignatures
recordSignature (Collecting context candidate signatures) number party signature =
  Update
    (Collecting context candidate (Map.insert party signature signatures))
    TransactionsUnchanged
    [PartySignedSnapshot number party signature]

confirm ::
  IsTx tx =>
  HeadId ->
  State tx 'CollectingSignatures ->
  MultiSignature (Snapshot tx) ->
  Update tx 'AwaitingRequest
confirm headId (Collecting context candidate _) signatures =
  let snapshot = Cached.snapshot candidate.cachedSnapshot
   in Update
        (Idle (adopt context snapshot signatures) $ Just snapshot.number)
        ReconcileConfirmedSnapshot
        [SnapshotConfirmed headId Nothing signatures]

adoptSnapshot ::
  IsTx tx =>
  HeadId ->
  State tx from ->
  Snapshot tx ->
  MultiSignature (Snapshot tx) ->
  Update tx 'AwaitingRequest
adoptSnapshot headId state snapshot signatures =
  Update
    (Idle (adopt (contextOf state) snapshot signatures) $ Just snapshot.number)
    ReconcileConfirmedSnapshot
    [SnapshotConfirmed headId (Just snapshot) signatures]

clear ::
  HeadId ->
  State tx from ->
  SnapshotNumber ->
  Update tx 'AwaitingRequest
clear headId state number =
  let context = contextOf state
      maybeNumber = \case
        InitialSnapshot{} -> Nothing
        ConfirmedSnapshot{} -> Just number
   in Update
        (Idle context $ maybeNumber context.confirmed)
        ResetTransactionState
        [LocalStateCleared headId number]

adopt ::
  IsTx tx =>
  Context tx ->
  Snapshot tx ->
  MultiSignature (Snapshot tx) ->
  Context tx
adopt context snapshot signatures =
  context
    { confirmed = signed
    , finalizedCommit = retain (isJust snapshot.utxoToCommit && isJust snapshot.depositTxId) context.finalizedCommit
    , finalizedDecommit = retain (isJust snapshot.utxoToDecommit) context.finalizedDecommit
    }
 where
  signed = ConfirmedSnapshot snapshot signatures
  retain = retainConfirmedSettlement context.chainSlot context.version signed

contextOf :: State tx phase -> Context tx
contextOf = \case
  Idle context _ -> context
  Requested context _ _ -> context
  Awaiting context _ _ _ -> context
  Collecting context _ _ -> context

withContext :: Context tx -> State tx phase -> State tx phase
withContext context = \case
  Idle _ number -> Idle context number
  Requested _ lastSeen requested -> Requested context lastSeen requested
  Awaiting _ lastSeen requested ids -> Awaiting context lastSeen requested ids
  Collecting _ candidate signatures -> Collecting context candidate signatures

view :: State tx phase -> SnapshotState tx
view state = Port.SnapshotState{..}
 where
  Context{..} = contextOf state
  seen = case state of
    Idle _ number ->
      maybe NoSeenSnapshot LastSeenSnapshot number
    Requested _ lastSeen requested ->
      RequestedSnapshot lastSeen requested
    Awaiting _ lastSeen requested ids ->
      AwaitingSnapshotTransactions lastSeen requested ids
    Collecting _ Candidate{cachedSnapshot} signatories ->
      SeenSnapshot{cachedSnapshot, signatories}

viewInitial :: InitialState (State tx) -> SnapshotState tx
viewInitial initial = withInitialState initial $ \state _ -> view state

mkSnapshotOutput :: Update tx phase -> SnapshotOutput tx
mkSnapshotOutput (Update next transactionUpdate events) =
  SnapshotOutput{snapshots = InitialState next, refusal = Nothing, ..}
