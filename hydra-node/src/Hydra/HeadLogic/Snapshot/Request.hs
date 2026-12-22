{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Hydra.HeadLogic.Snapshot.Request (
  SnapshotRequest,
  RequestContext,
  currentRequestContext,
  settledRequestContext,
  contextDecommit,
  contextSettlingCommit,
  buildRequest,
  chainedRequest,
  maxTxsPerSnapshot,
  requestNumber,
  requestTxs,
  requestDecommitTx,
  requestDepositTxId,
  requestMessage,
  requestMatches,
  DecommitStatus (..),
  SettlingCommit (..),
  isLeader,
  existingDeposit,
  depositCandidates,
  nextActiveDepositId,
  selectNextDeposit,
  decommitStatus,
  nextSnapshotRequest,
  chainedSnapshotRequest,
  buildSnapshotRequest,
  settlingCommitAtPeriod,
) where

import Data.List (elemIndex, minimumBy)
import Data.Map.Strict qualified as Map (lookup, toList)
import Data.Sequence qualified as Seq (take)
import Hydra.API.ServerOutput qualified as ServerOutput
import Hydra.HeadLogic.Limits (SnapshotLimits)
import Hydra.HeadLogic.Outcome (Effect (ClientEffect))
import Hydra.HeadLogic.Program (Program, emit)
import Hydra.HeadLogic.Rules.Deposit qualified as DepositAdmission
import Hydra.HeadLogic.Rules.SnapshotPolicy qualified as Policy
import Hydra.HeadLogic.Snapshot.Capacity (checkSnapshotCapacity)
import Hydra.HeadLogic.Snapshot.Settlement (
  matchesSnapshotDecommit,
  settledUTxO,
 )
import Hydra.HeadLogic.State (
  CoordinatedHeadState (..),
 )
import Hydra.HeadLogic.Transaction.Outputs (
  absorbable,
  namesNoneOf,
 )
import Hydra.Network.Message (Message (ReqSn))
import Hydra.Node.State (
  Deposit (..),
  DepositStatus (..),
  PendingDeposits,
 )
import Hydra.Prelude hiding (state)
import Hydra.Tx (
  HeadId,
  IsTx (..),
  TxIdType,
  UTxOType,
  utxoFromTx,
  withoutUTxO,
 )
import Hydra.Tx.DepositPeriod (DepositPeriod (..))
import Hydra.Tx.HeadParameters (HeadParameters (..))
import Hydra.Tx.Party (Party)
import Hydra.Tx.Snapshot (
  Snapshot (..),
  SnapshotNumber,
  SnapshotVersion,
  getSnapshot,
 )
import Hydra.UserValidation (PolicyViolation)

data DecommitStatus tx
  = NoDecommit
  | AwaitingInputs tx
  | ReadyToDecommit tx
  | CarryDecommit tx

pendingDecommit :: DecommitStatus tx -> Maybe tx
pendingDecommit = \case
  NoDecommit -> Nothing
  AwaitingInputs tx -> Just tx
  ReadyToDecommit tx -> Just tx
  CarryDecommit tx -> Just tx

-- | Inputs for one selection decision. The caller still decides when to request
-- a round, whether empty work is useful, and whether to retain a request marker.
data RequestContext tx = RequestContext
  { contextVersion :: SnapshotVersion
  , contextSnapshot :: Snapshot tx
  , contextTransactions :: ~(Seq tx)
  , contextDeposits :: ~(PendingDeposits tx)
  , contextSelectedDeposit :: Maybe (TxIdType tx)
  , contextDecommit :: ~(DecommitStatus tx)
  , contextSettlingCommit :: ~(Maybe (SettlingCommit tx))
  }

isLeader :: HeadParameters -> Party -> SnapshotNumber -> Bool
isLeader HeadParameters{parties} p sn =
  case p `elemIndex` parties of
    Just i -> ((fromIntegral sn - 1) `mod` length parties) == i
    _ -> False

-- ** Closing the Head

-- | A selected deposit must still be registered and unexpired. Expiry retains
-- the entry for recovery, so the selected identifier alone is not enough.
existingDeposit ::
  IsTx tx =>
  PendingDeposits tx ->
  Maybe (TxIdType tx) ->
  Maybe (TxIdType tx, Deposit tx)
existingDeposit pendingDeposits currentDeposit =
  case currentDeposit of
    Nothing -> Nothing
    Just depositTxId ->
      case Map.lookup depositTxId pendingDeposits of
        Nothing -> Nothing
        Just deposit
          | deposit.status == Expired -> Nothing
          | otherwise -> Just (depositTxId, deposit)

-- | Find the oldest non-empty active deposit the request being built can
-- absorb ('absorbable'), if any. Deposits are selected in FIFO order by their
-- 'created' timestamp.
nextActiveDepositId ::
  IsTx tx =>
  (UTxOType tx -> Bool) ->
  PendingDeposits tx ->
  Maybe (TxIdType tx)
nextActiveDepositId absorbableHere deposits =
  let eligibleDeposits =
        filter
          (\(_, Deposit{deposited, status}) -> deposited /= mempty && status == Active && absorbableHere deposited)
          (Map.toList deposits)
   in case eligibleDeposits of
        [] -> Nothing
        xs -> Just (fst (minimumBy (comparing ((.created) . snd)) xs))

-- | Select the deposit to include in the next snapshot.
--
-- Prefers a deposit already tracked in 'currentDepositTxId' (if still pending).
-- Falls back to the oldest active deposit from 'pendingDeposits' the request
-- can absorb ('absorbable'), but only when neither a decommit is pending nor
-- the last confirmed snapshot's commit is still settling (to avoid
-- double-posting 'IncrementTx' before 'CommitFinalized' removes the deposit).
selectNextDeposit ::
  IsTx tx =>
  -- | Whether the request being built can absorb a deposit of these outputs,
  -- see 'absorbable'.
  (UTxOType tx -> Bool) ->
  PendingDeposits tx ->
  Maybe (TxIdType tx) ->
  -- | Pending decommit tx
  Maybe tx ->
  Maybe (TxIdType tx)
selectNextDeposit absorbableHere pendingDeposits currentDepositTxId mDecommitTx =
  fst <$> listToMaybe (depositCandidates absorbableHere pendingDeposits currentDepositTxId mDecommitTx)

-- | A capacity- and policy-checked proposal. Only the selector constructs it;
-- callers cannot replace its contents. Followers check ledger validity separately.
data SnapshotRequest tx = SnapshotRequest
  { selectedHeadId :: HeadId
  , selectedVersion :: SnapshotVersion
  , selectedNumber :: SnapshotNumber
  , selectedTransactions :: [tx]
  , selectedDecommit :: Maybe tx
  , selectedDeposit :: Maybe (TxIdType tx)
  }

-- | Keep only the proposal fields after validating the complete candidate.
fromCheckedCandidate :: Policy.Checked tx -> SnapshotRequest tx
fromCheckedCandidate checked =
  let candidate = Policy.checkedCandidate checked
   in SnapshotRequest
        { selectedHeadId = candidate.previous.headId
        , selectedVersion = candidate.version
        , selectedNumber = candidate.previous.number + 1
        , selectedTransactions = candidate.transactions
        , selectedDecommit = candidate.decommit
        , selectedDeposit = fst <$> candidate.deposit
        }

requestNumber :: SnapshotRequest tx -> SnapshotNumber
requestNumber = selectedNumber
requestTxs :: SnapshotRequest tx -> [tx]
requestTxs = selectedTransactions
requestDecommitTx :: SnapshotRequest tx -> Maybe tx
requestDecommitTx = selectedDecommit
requestDepositTxId :: SnapshotRequest tx -> Maybe (TxIdType tx)
requestDepositTxId = selectedDeposit

decommitStatus ::
  IsTx tx =>
  SnapshotVersion ->
  Snapshot tx ->
  Maybe tx ->
  DecommitStatus tx
decommitStatus headVersion snapshot = \case
  Nothing -> NoDecommit
  Just tx
    | headVersion == snapshot.version && snapshot.utxoToDecommit == Just (utxoFromTx tx) -> CarryDecommit tx
    | txInputsAvailable tx (settledUTxO headVersion snapshot) -> ReadyToDecommit tx
    | otherwise -> AwaitingInputs tx

-- | Try the selected unexpired deposit first, then active alternatives in
-- creation order. A pending decommit prevents selecting an alternative.
depositCandidates ::
  IsTx tx =>
  (UTxOType tx -> Bool) ->
  PendingDeposits tx ->
  Maybe (TxIdType tx) ->
  Maybe tx ->
  [(TxIdType tx, Deposit tx)]
depositCandidates absorbableHere pendingDeposits currentDepositTxId mDecommitTx =
  preferred <> alternatives
 where
  preferred =
    [ entry
    | entry@(_, Deposit{deposited}) <- maybeToList $ existingDeposit pendingDeposits currentDepositTxId
    , deposited /= mempty
    , absorbableHere deposited
    ]

  alternatives
    | isJust mDecommitTx = []
    | otherwise = sortOn ((.created) . snd) eligible

  eligible =
    [ (depositTxId, deposit)
    | (depositTxId, deposit@Deposit{deposited, status}) <- Map.toList pendingDeposits
    , Just depositTxId /= currentDepositTxId
    , status == Active
    , deposited /= mempty
    , absorbableHere deposited
    ]

currentRequestContext ::
  IsTx tx =>
  DepositPeriod ->
  UTCTime ->
  PendingDeposits tx ->
  CoordinatedHeadState tx ->
  RequestContext tx
currentRequestContext period now deposits state =
  (settledRequestContext state.version previous deposits state)
    { contextSettlingCommit = settlingCommitAtPeriod period state.version now deposits previous
    }
 where
  previous = getSnapshot state.confirmedSnapshot

settledRequestContext ::
  IsTx tx =>
  SnapshotVersion ->
  Snapshot tx ->
  PendingDeposits tx ->
  CoordinatedHeadState tx ->
  RequestContext tx
settledRequestContext version previous deposits state =
  RequestContext
    version
    previous
    state.localTxs
    deposits
    state.currentDepositTxId
    (decommitStatus version previous state.decommitTx)
    Nothing

buildRequest :: IsTx tx => SnapshotLimits -> RequestContext tx -> Program tx (Maybe (SnapshotRequest tx, Bool))
buildRequest limits RequestContext{..} =
  buildSnapshotRequest
    limits
    contextVersion
    contextSnapshot
    contextTransactions
    contextDeposits
    contextSelectedDeposit
    contextDecommit
    contextSettlingCommit

chainedRequest ::
  IsTx tx =>
  SnapshotLimits ->
  RequestContext tx ->
  Program tx (Maybe (SnapshotRequest tx))
chainedRequest limits context = usefulRequest <$> buildRequest limits context

usefulRequest :: Maybe (SnapshotRequest tx, Bool) -> Maybe (SnapshotRequest tx)
usefulRequest built = do
  (request, useful) <- built
  request <$ guard useful

-- | Construct a proposal, including an empty round when requested by the caller
-- (for example, to drop an expired settling commit). Both fanout alternatives
-- must fit before a request can leave the selector.
nextSnapshotRequest ::
  IsTx tx =>
  SnapshotLimits ->
  SnapshotVersion ->
  Snapshot tx ->
  Seq tx ->
  PendingDeposits tx ->
  Maybe (TxIdType tx) ->
  DecommitStatus tx ->
  Maybe (SettlingCommit tx) ->
  Program tx (Maybe (SnapshotRequest tx))
nextSnapshotRequest limits version previous txs deposits selected decommit settling =
  fmap fst <$> buildSnapshotRequest limits version previous txs deposits selected decommit settling

-- | Start another round for transactions, a new deposit, a newly ready decommit,
-- or pruning blocked work. Carrying an incremental action alone is insufficient.
chainedSnapshotRequest ::
  IsTx tx =>
  SnapshotLimits ->
  SnapshotVersion ->
  Snapshot tx ->
  Seq tx ->
  PendingDeposits tx ->
  Maybe (TxIdType tx) ->
  DecommitStatus tx ->
  Maybe (SettlingCommit tx) ->
  Program tx (Maybe (SnapshotRequest tx))
chainedSnapshotRequest limits version previous txs deposits selected decommit settling =
  usefulRequest <$> buildSnapshotRequest limits version previous txs deposits selected decommit settling

-- | Select the longest admissible prefix within the transaction cap. A later
-- merge cannot make an overflowing prefix requestable. An empty request prunes
-- the blocked transaction, allowing independent work behind it to proceed.
buildSnapshotRequest ::
  forall tx.
  IsTx tx =>
  SnapshotLimits ->
  SnapshotVersion ->
  Snapshot tx ->
  Seq tx ->
  PendingDeposits tx ->
  Maybe (TxIdType tx) ->
  DecommitStatus tx ->
  Maybe (SettlingCommit tx) ->
  Program tx (Maybe (SnapshotRequest tx, Bool))
buildSnapshotRequest limits version previous localTxs pendingDeposits currentDepositTxId decommit settling =
  selectRequest
 where
  validateRequest :: Maybe (Policy.Candidate tx, b) -> Program tx (Maybe (SnapshotRequest tx, b))
  validateRequest = \case
    Nothing -> pure Nothing
    Just (request, useful) -> do
      result <- Policy.validate request
      case result of
        Right checked -> pure $ Just (fromCheckedCandidate checked, useful)
        Left (Policy.Failure failedTx violation) -> do
          emit $
            ClientEffect $
              ServerOutput.SnapshotRequestRejectedByPolicy
                { headId = previous.headId
                , snapshotNumber = previous.number + 1
                , transactionId = txId <$> failedTx
                , depositTxId = fst <$> request.deposit
                , policyViolation = violation
                }
          pure Nothing
  selectRequest :: Program tx (Maybe (SnapshotRequest tx, Bool))
  selectRequest
    | version == previous.version
    , isJust previous.utxoToDecommit = case decommit of
        CarryDecommit tx
          | matchesSnapshotDecommit previous tx ->
              validateRequest $ build Nothing (Just tx) hasPending
        _ -> pure Nothing
    | otherwise = case settling of
        Just (ContinueCommit entry) ->
          validateRequest $ build (Just entry) Nothing hasPending
        Just DropCommit -> validateRequest withoutDeposit
        Nothing ->
          selectDepositRequest (depositCandidates canAbsorb pendingDeposits currentDepositTxId (pendingDecommit decommit))

  -- A deposit must fit every transaction prefix, not just the final UTxO.
  -- Try another deposit on failure, then fall back to work without a deposit.
  selectDepositRequest :: [(TxIdType tx, Deposit tx)] -> Program tx (Maybe (SnapshotRequest tx, Bool))
  selectDepositRequest [] = validateRequest withoutDeposit
  selectDepositRequest ((depositId, deposit) : rest) = do
    result <- runExceptT $ do
      validatedDeposit <- ExceptT $ DepositAdmission.validate limits depositId requestedUTxO deposit
      ExceptT $ first toDepositFailure <$> Policy.validateWithAdmittedDeposit version previous (fst ordinaryRequest) validatedDeposit
    case result of
      Left (DepositAdmission.PolicyRejected violation) -> reportRejectedDeposit depositId violation *> selectDepositRequest rest
      Left DepositAdmission.CapacityExceeded{} -> selectDepositRequest rest
      Right checked -> pure $ Just (fromCheckedCandidate checked, True)

  toDepositFailure :: Policy.Failure tx -> DepositAdmission.Failure
  toDepositFailure (Policy.Failure _ violation) =
    DepositAdmission.PolicyRejected violation

  reportRejectedDeposit :: TxIdType tx1 -> PolicyViolation -> Program tx1 ()
  reportRejectedDeposit depositId violation =
    emit $
      ClientEffect $
        ServerOutput.DepositRejectedByPolicy
          { headId = previous.headId
          , snapshotNumber = previous.number + 1
          , rejectedDepositTxId = depositId
          , policyViolation = violation
          }

  utxo = settledUTxO version previous
  candidates = toList (Seq.take maxTxsPerSnapshot localTxs)
  hasPending = not (null candidates)

  withoutDeposit :: Maybe (Policy.Candidate tx, Bool)
  withoutDeposit = case decommit of
    ReadyToDecommit tx -> build Nothing (Just tx) True
    CarryDecommit tx -> build Nothing (Just tx) hasPending
    _ -> build Nothing Nothing hasPending

  -- A new deposit must fit beside the actual request. Deposits that do not fit
  -- wait; they do not prevent ordinary transactions from being requested.
  canAbsorb :: UTxOType tx -> Bool
  canAbsorb = absorbable utxo candidates

  ordinaryRequest :: ([tx], UTxOType tx)
  ordinaryRequest = requestable utxo Nothing Nothing

  requestedUTxO :: UTxOType tx
  requestedUTxO = snd ordinaryRequest

  build :: Maybe (TxIdType tx, Deposit tx) -> Maybe tx -> b -> Maybe (Policy.Candidate tx, b)
  build commit decommitTx useful = do
    let commitUTxO = (.deposited) . snd <$> commit
        decommitUTxO = utxoFromTx <$> decommitTx
        active = case decommitTx of
          Just tx -> applyTxTo tx utxo `withoutUTxO` utxoFromTx tx
          Nothing -> utxo
    guard $ isRight (checkSnapshotCapacity limits active commitUTxO decommitUTxO)
    let (txs, _) = requestable active commitUTxO decommitUTxO
    pure (makeRequest txs decommitTx commit, useful)

  makeRequest :: [tx] -> Maybe tx -> Maybe (TxIdType tx, Deposit tx) -> Policy.Candidate tx
  makeRequest = Policy.Candidate version previous

  requestable :: UTxOType tx -> Maybe (UTxOType tx) -> Maybe (UTxOType tx) -> ([tx], UTxOType tx)
  requestable active commit decommitUTxO = go active candidates
   where
    held = utxo <> fold commit
    go u [] = ([], u)
    go u (tx : rest)
      | namesNoneOf (utxoFromTx tx) held
      , let next = applyTxTo tx u
      , isRight (checkSnapshotCapacity limits next commit decommitUTxO) =
          let (txs, after) = go next rest in (tx : txs, after)
      | otherwise = ([], u)

-- | The message and retained request marker derive from the same proposal.
requestMessage :: IsTx tx => SnapshotRequest tx -> Message tx
requestMessage request =
  ReqSn
    request.selectedVersion
    (requestNumber request)
    (txId <$> requestTxs request)
    (requestDecommitTx request)
    (requestDepositTxId request)

-- | A proposal is consumed in the invocation that selects it. These coordinates
-- also prevent retaining it across a confirmation, version change or new Head.
-- Its decommit must still satisfy the current certificate's carry obligation.
requestMatches :: IsTx tx => HeadId -> SnapshotVersion -> Snapshot tx -> SnapshotRequest tx -> Bool
requestMatches headId version previous request =
  request.selectedHeadId == headId
    && request.selectedVersion == version
    && requestNumber request == previous.number + 1
    && ( version /= previous.version
          || isNothing previous.utxoToDecommit
          || (isNothing (requestDepositTxId request) && maybe False (matchesSnapshotDecommit previous) (requestDecommitTx request))
       )

-- | What the next request does with a commit the confirmed snapshot claims but
-- whose increment has not landed. Leaders and followers decide it the same way.
data SettlingCommit tx
  = -- | The increment may still land: every request must carry the commit.
    ContinueCommit (TxIdType tx, Deposit tx)
  | -- | The increment can no longer land: the deposit was recovered, or its
    -- deadline passed by more than 'depositPeriod' (a margin for rollbacks).
    -- 'Expired' is not enough: it is set before the deadline.
    DropCommit

settlingCommitAtPeriod :: IsTx tx => DepositPeriod -> SnapshotVersion -> UTCTime -> PendingDeposits tx -> Snapshot tx -> Maybe (SettlingCommit tx)
settlingCommitAtPeriod depositPeriod version chainTime pendingDeposits Snapshot{utxoToCommit, depositTxId, version = snapshotVersion}
  | version /= snapshotVersion || isNothing utxoToCommit = Nothing
  | otherwise =
      let claimedDeposit = (\claimed -> (claimed,) <$> Map.lookup claimed pendingDeposits) =<< depositTxId
       in Just $ case claimedDeposit of
            Just claimed@(_, Deposit{deadline})
              | chainTime <= addUTCTime (toNominalDiffTime depositPeriod) deadline -> ContinueCommit claimed
            -- Also for snapshots without a 'depositTxId' (before 2.4.0).
            _ -> DropCommit

-- | Maximum number of transaction ids per snapshot. This effectively limits our
-- "block size" and ensures it does not grow arbitrarily with the backlog of
-- pending transactions (localTxs). Only applied when requesting snapshots as
-- a leader; followers accept larger requests, so this can change without a
-- coordinated upgrade.
--
-- 4000 was chosen from backlog-drain sweeps at caps 1000 to 8000 (see
-- hydra-cluster/bench/BASELINES.md): per-round costs scale with the backlog,
-- so under sustained overload larger caps drain strictly faster (2.7x at
-- 4000 vs 1000 on a 24k-tx backlog) with lower confirmation latency and
-- lower peak memory, while the cap never binds under light load. Gains taper
-- beyond 4000 and worst-case round size keeps growing (ReqSn bytes, failed
-- round rework, follower reapply stall), so we stop at roughly 10x below
-- etcd's 1.5MiB request limit, which a too-large ReqSn would wedge on.
maxTxsPerSnapshot :: Int
maxTxsPerSnapshot = 4000
