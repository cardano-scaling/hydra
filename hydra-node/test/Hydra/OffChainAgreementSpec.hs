-- | Off-chain differential (real-node bindings): the Agda-extracted §6 handler decisions
-- ("Hydra.Agda.OffChainReference") checked against the REAL 'Hydra.HeadLogic.update' outcomes, not
-- against transcriptions of the figure. This extends 'Hydra.OffChainLeaderSpec' (which binds
-- @leaderRef@ to the real @isLeader@) to three more decisions, closing the figure↔Agda↔Haskell loop:
--
--   * @signEligibleRef@ vs @onOpenNetworkReqSn@: we drive 'update' with a @ReqSn@ over an open state
--     with version v̂ and a settled snapshot ŝ (confirmed = seen, nothing in flight) and binarise the
--     outcome: ACCEPT iff the node reaches the signing continuation ('SnapshotRequested' + an @AckSn@
--     effect). The node splits the figure's single @require@ into an Error (number:
--     'ReqSnNumberInvalid', leader: 'ReqSnNotLeader') and a Wait (version: 'WaitOnSnapshotVersion',
--     so a follower behind on the version bump does not drop the message); Error and Wait both map to
--     non-accept. The reference's leader input is resolved by the EXTRACTED @leaderRef@ (itself bound
--     to the real @isLeader@ in 'Hydra.OffChainLeaderSpec'), so the composed decision is fully Agda-derived.
--
--   * @reqDecEligibleRef@ vs @onOpenNetworkReqDec@: ACCEPT iff the node records the decommit
--     ('DecommitRecorded'). A PENDING deposit makes the node WAIT ('WaitOnUnresolvedCommit') at
--     ttl > 0, and so does an in-flight decommit ('WaitOnNotApplicableDecommitTx' with
--     'DecommitAlreadyInFlight'); both are non-accept. The commit axis is the reference's
--     'HsPendingCommit', not a Bool, so this test cannot decide which commits count: an expired or
--     already-recovered deposit is a state the node reaches (it clears @currentDepositTxId@ on
--     neither) and the reference is what says those do not block.
--
--   * @reqSnNotBothRef@ / @reqSnDecommitOutputsRef@ / @reqSnDepositSettledRef@ vs
--     @onOpenNetworkReqSn@'s incremental-action guards: a request carrying both a deposit and a
--     decommit is 'ReqSnBothCommitAndDecommit'; a decommit producing no outputs is
--     'ReqSnDecommitNoOutputs'; and settling a same-version pending commit requires the request to
--     name the deposit bound into the confirmed snapshot by tx-id ('ReqSnCommitNotSettled'
--     otherwise) - the look-alike-deposit case, where content matches and only identity differs.
--
--   * @reqSnDecommitSettledRef@ vs @onOpenNetworkReqSn@'s @requireApplicableDecommitTx@: settling
--     a same-version pending decommit requires the request to carry a decommit with the same
--     outputs; one dropping it, carrying another, or claiming a deposit in its place is
--     'ReqSnDecommitNotSettled'.
--
--   * @reqSnDepositDisjointRef@ vs @onOpenNetworkReqSn@'s @absorbable@ guard: a requested deposit
--     naming an active output or an output any requested transaction creates is
--     'ReqSnDepositOutputsHeld', including outputs spent in that request; one naming neither is
--     signed. Cardano's TxId/index identity is pinned separately in "Hydra.HeadLogicSpec".
--
--   * @depositStatusRef@ vs the deposit-status transition the node applies on a chain 'Tick'
--     ('onOpenChainTick' via @determineNextDepositStatus@): starting from a fresh Inactive deposit,
--     one tick at time t yields 'DepositExpired' / 'DepositActivated' / no status event, mapping to
--     ExpiredS / ActiveS / InactiveS.
--
--   * @notAlreadySignedRef@ vs @onOpenNetworkAckSn@'s @requireNotSignedYet@: over a directly
--     constructed in-flight 'SeenSnapshot' whose signatories map holds REAL signatures, an @AckSn@
--     from a sender already in the map is the node's 'SnapshotAlreadySigned'; a fresh sender is not.
--
--   * @allSignedRef@ vs the round completion of @onOpenNetworkAckSn@: a fresh sender's ack CONFIRMS
--     (the node aggregates the real signatures in order and verifies the real multisignature before
--     emitting 'SnapshotConfirmed') exactly when it completes the n-of-n signer set; the composed
--     decision is @notAlreadySignedRef ∧ allSignedRef (sender ∷ Σ̂)@.
--
--   * @contestEligibleRef@ vs @onOpenChainCloseTx@: observing a close of snapshot s_c while our
--     confirmed snapshot is S̄.s posts a 'ContestTx' exactly when S̄.s > s_c.
--
-- Domain note (deposit status): the extracted decision uses Nat truncated subtraction for
-- @deadline − T_deposit@ whereas the node subtracts over 'UTCTime'; the two agree whenever
-- @deadline ≥ T_deposit@, which the protocol guarantees (an observed deposit deadline sits a full
-- deposit period after creation). The property therefore quantifies over that domain, with all times
-- as whole POSIX seconds (exact in both representations).
--
-- Scope note (ackSn): the extracted guards model the COUNTING decisions (who signed, n-of-n); the
-- collected signatures themselves are held healthy, exactly as the on-chain reference holds crypto
-- conjuncts healthy. The real node additionally verifies the aggregate multisignature at
-- confirmation; a corrupt collected signature makes it reject ('InvalidMultisignature') where the
-- counting reference alone would accept, demonstrated as a validator-only rejection below.
module Hydra.OffChainAgreementSpec (spec) where

import Hydra.Prelude
import Test.Hydra.Prelude

import Data.Map.Strict qualified as Map
import Data.Secret (Secret)
import Data.Sequence qualified as Seq
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Hydra.API.ServerOutput (DecommitInvalidReason (..))
import Hydra.Agda.OffChainReference (
  HsDepositStatus (..),
  HsPendingCommit (..),
  accumulatorCapacityRef,
  allSignedRef,
  contestEligibleRef,
  decommitCapacityRef,
  depositStatusRef,
  leaderRef,
  notAlreadySignedRef,
  pendingTxFitsRef,
  reqDecEligibleRef,
  reqSnDecommitOutputsRef,
  reqSnDecommitSettledRef,
  reqSnDepositDisjointRef,
  reqSnDepositSettledRef,
  reqSnNotBothRef,
  signEligibleRef,
  snapshotCapacityRef,
 )
import Hydra.Chain (ChainEvent (..), OnChainTx (..), PostChainTx (..))
import Hydra.HeadLogicSpec (assertWait, inOpenState, inOpenState', observeTx, receiveMessageFrom, testSnapshot)
import Hydra.Ledger.Simple (SimpleTx (..), simpleLedger)
import Hydra.Network.Message (Message (..))
import Hydra.Node.Environment (Environment (..))
import Hydra.Node.HeadLogic (
  CoordinatedHeadState (..),
  Effect (..),
  HeadState (..),
  Input (..),
  LogicError (..),
  OpenState (..),
  Outcome (..),
  RequirementFailure (..),
  SeenSnapshot (..),
  StateChanged (..),
  WaitReason (..),
  aggregateState,
  mkSeenSnapshot,
  update,
 )
import Hydra.Node.State (Deposit (..), DepositStatus (..), NodeState (..), trackedFromPending)
import Hydra.Options (defaultContestationPeriod, defaultDepositActivation, defaultDepositPeriod, defaultUnsyncedPeriod)
import Hydra.Prelude qualified as Prelude
import Hydra.Tx.Accumulator qualified as Accumulator
import Hydra.Tx.Crypto (HydraKey, Signature, SigningKey, aggregate, sign)
import Hydra.Tx.IsTx (TxIdType, UTxOType, applyTxTo, outputsOfUTxO, txId, utxoFromTx)
import Hydra.Tx.Party (Party)
import Hydra.Tx.Snapshot (ConfirmedSnapshot (..), Snapshot (..))
import Test.Hydra.Ledger.Simple (utxoRef, utxoRefs)
import Test.Hydra.Tx.Fixture (alice, aliceSk, bob, bobSk, carol, carolSk, deriveOnChainId, testHeadId)
import Test.QuickCheck (choose, conjoin, counterexample, elements, forAll, sublistOf, (===))

threeParties :: [Party]
threeParties = [alice, bob, carol]

-- The node under test is alice; the handlers' guards concern the SENDER, so one env suffices.
aliceEnv :: Environment
aliceEnv =
  Environment
    { party = alice
    , signingKey = aliceSk
    , otherParties = [bob, carol]
    , contestationPeriod = defaultContestationPeriod
    , depositPeriod = defaultDepositPeriod
    , depositActivation = defaultDepositActivation
    , unsyncedPeriod = defaultUnsyncedPeriod
    , participants = deriveOnChainId <$> threeParties
    , configuredPeers = ""
    , configuredPolicy = Nothing
    }

-- 'update' ignores the wall clock on the NetworkInput path; any fixed time works.
time0 :: UTCTime
time0 = posixSecondsToUTCTime 0

posixTime :: Integer -> UTCTime
posixTime = posixSecondsToUTCTime . fromInteger

-- ── reqSn signing eligibility ────────────────────────────────────────────────────────────────────────

-- Open state with version v̂ and a settled snapshot ŝ: confirmed = seen (nothing in flight), so the
-- handler's wait-guards outside the modeled decision (ŝ = S̄.s) hold by construction.
reqSnState :: Integer -> Integer -> NodeState SimpleTx
reqSnState vHat sHat =
  inOpenState' threeParties $
    CoordinatedHeadState
      { localUTxO = mempty
      , allTxs = mempty
      , localTxs = mempty
      , confirmedSnapshot =
          if sHat == 0
            then InitialSnapshot testHeadId
            else ConfirmedSnapshot (testSnapshot (fromInteger sHat) (fromInteger vHat) [] mempty) (aggregate [])
      , seenSnapshot = if sHat == 0 then NoSeenSnapshot else LastSeenSnapshot (fromInteger sHat)
      , currentDepositTxId = Nothing
      , decommitTx = Nothing
      , version = fromInteger vHat
      , finalizedCommit = Nothing
      , finalizedDecommit = Nothing
      }

-- Run the REAL handler on a (v, s) request from the given sender.
reqSnOutcome :: Integer -> Integer -> Integer -> Integer -> Party -> Outcome SimpleTx
reqSnOutcome vHat sHat v s sender =
  update aliceEnv simpleLedger time0 (reqSnState vHat sHat) $
    receiveMessageFrom sender (ReqSn (fromInteger v) (fromInteger s) [] Nothing Nothing)

-- ACCEPT iff the node reaches the signing continuation; Error and Wait are both non-accept.
reqSnAccepts :: Outcome SimpleTx -> Bool
reqSnAccepts = \case
  Continue{stateChanges} -> any isRequested stateChanges
  _ -> False
 where
  isRequested :: StateChanged SimpleTx -> Bool
  isRequested = \case
    SnapshotRequested{} -> True
    _ -> False

-- ── reqDec eligibility ───────────────────────────────────────────────────────────────────────────────

-- The requested decommit (no inputs, so it applies to any local UTxO) and a distinct in-flight one.
requestedDecommit :: SimpleTx
requestedDecommit = SimpleTx 1 mempty (utxoRef 1)

inFlightDecommit :: SimpleTx
inFlightDecommit = SimpleTx 2 mempty (utxoRef 2)

-- Open state on the reqDec decision's domain: a recorded pending commit in each of the states the
-- reference distinguishes, and/or an in-flight decommit (tx_ω ≠ ⊥).
--
-- The commit axis is 'HsPendingCommit' and not a Bool, and the whole point is that this function has
-- no say in which of its cases blocks a decommit: it only has to build the state each case names,
-- and 'reqDecEligibleRef' decides. Recording a deposit id whose deposit has expired, or is no longer
-- registered, are both states the node reaches and clears the id in neither.
reqDecState :: HsPendingCommit -> Bool -> NodeState SimpleTx
reqDecState commit decommitInFlight =
  (inOpenState' threeParties headState){deposits = trackedFromPending registry}
 where
  headState =
    CoordinatedHeadState
      { localUTxO = mempty
      , allTxs = mempty
      , localTxs = mempty
      , confirmedSnapshot = InitialSnapshot testHeadId
      , seenSnapshot = NoSeenSnapshot
      , currentDepositTxId = case commit of
          NoCommitP -> Nothing
          _ -> Just reqDecDepositTxId
      , decommitTx = if decommitInFlight then Just inFlightDecommit else Nothing
      , version = 0
      , finalizedCommit = Nothing
      , finalizedDecommit = Nothing
      }
  registry = case commit of
    NoCommitP -> mempty
    -- recorded but unregistered: what 'DepositRecovered' leaves behind
    CommitGoneP -> mempty
    CommitPendingP -> Map.singleton reqDecDepositTxId (mkReqDecDeposit Active)
    CommitExpiredP -> Map.singleton reqDecDepositTxId (mkReqDecDeposit Expired)

-- Capacity fixtures vary the confirmed and optimistic ledgers independently;
-- pending local transactions may have changed the available space.
capacityState :: UTxOType SimpleTx -> UTxOType SimpleTx -> [SimpleTx] -> Maybe (UTxOType SimpleTx) -> NodeState SimpleTx
capacityState optimisticUTxO confirmed pendingTxs mCommit =
  (inOpenState' threeParties chs){deposits = trackedFromPending registry}
 where
  chs =
    CoordinatedHeadState
      { localUTxO = optimisticUTxO
      , allTxs = Map.fromList [(txId tx, tx) | tx <- pendingTxs]
      , localTxs = Seq.fromList pendingTxs
      , confirmedSnapshot = ConfirmedSnapshot capacitySnapshot (aggregate [])
      , seenSnapshot = LastSeenSnapshot 0
      , currentDepositTxId = 7 <$ mCommit
      , decommitTx = Nothing
      , version = 0
      , finalizedCommit = Nothing
      , finalizedDecommit = Nothing
      }
  capacitySnapshot :: Snapshot SimpleTx
  capacitySnapshot =
    (testSnapshot 0 0 [] confirmed)
      { utxoToCommit = mCommit
      , depositTxId = 7 <$ mCommit
      , accumulator = fst accumulators
      , appliedAccumulator = snd accumulators
      }
  accumulators = Accumulator.buildFromSnapshotUTxOs @SimpleTx confirmed mCommit Nothing
  registry = case mCommit of
    Nothing -> mempty
    Just deposited -> Map.singleton 7 Deposit{headId = testHeadId, deposited, created = time0, deadline = addUTCTime 3600 time0, status = Active, depositSigners = mempty}

reqDecDepositTxId :: TxIdType SimpleTx
reqDecDepositTxId = 7

reqDecDepositedUTxO :: UTxOType SimpleTx
reqDecDepositedUTxO = utxoRef 9

mkReqDecDeposit :: DepositStatus -> Deposit SimpleTx
mkReqDecDeposit status =
  Deposit
    { headId = testHeadId
    , deposited = reqDecDepositedUTxO
    , created = time0
    , deadline = addUTCTime 3600 time0
    , status
    , depositSigners = mempty
    }

reqDecOutcome :: HsPendingCommit -> Bool -> Outcome SimpleTx
reqDecOutcome commit decommitInFlight =
  update aliceEnv simpleLedger time0 (reqDecState commit decommitInFlight) $
    receiveMessageFrom bob ReqDec{transaction = requestedDecommit}

reqDecAccepts :: Outcome SimpleTx -> Bool
reqDecAccepts = \case
  Continue{stateChanges} -> any isRecorded stateChanges
  _ -> False
 where
  isRecorded :: StateChanged SimpleTx -> Bool
  isRecorded = \case
    DecommitRecorded{} -> True
    _ -> False

-- ── reqSn incremental-action guards ──────────────────────────────────────────────────────────────────

-- A decommit producing no outputs: could never settle on-chain (the decrement validator requires a
-- materialized output), so the node rejects it at request time.
noOutputDecommit :: SimpleTx
noOutputDecommit = SimpleTx 3 mempty mempty

-- An Active deposit recording `utxoRef 9`, registered under the given tx-id. Two of these under
-- different ids share their content and are distinguishable only by identity.
activeDeposit9 :: Deposit SimpleTx
activeDeposit9 =
  Deposit
    { headId = testHeadId
    , deposited = utxoRef 9
    , created = posixTime 0
    , deadline = posixTime 100
    , status = Active
    , depositSigners = mempty
    }

-- Fresh open state with deposit 7 registered Active: the domain of the both/no-outputs guards
-- (the request is the first snapshot, alice leads it).
incActionState :: NodeState SimpleTx
incActionState = (inOpenState threeParties){deposits = trackedFromPending (Map.fromList [(7, activeDeposit9)])}

reqSnIncActionOutcome :: Maybe SimpleTx -> Maybe Integer -> Outcome SimpleTx
reqSnIncActionOutcome mDecommit mDeposit =
  update aliceEnv simpleLedger time0 incActionState $
    receiveMessageFrom alice (ReqSn 0 1 [] mDecommit mDeposit)

-- Same-version settlement: the confirmed snapshot (number 1, version 0) carries the pending commit
-- of deposit 7; deposits 7 and its look-alike 8 are both registered Active. A request for snapshot 2
-- at the same version must name deposit 7 - naming 8 settles a different deposit under the same
-- content.
settleState :: NodeState SimpleTx
settleState =
  (inOpenState' threeParties chs){deposits = trackedFromPending (Map.fromList [(7, activeDeposit9), (8, activeDeposit9)])}
 where
  chs =
    CoordinatedHeadState
      { localUTxO = mempty
      , allTxs = mempty
      , localTxs = mempty
      , confirmedSnapshot = ConfirmedSnapshot settleSnapshot (aggregate [])
      , seenSnapshot = LastSeenSnapshot 1
      , currentDepositTxId = Just 7
      , decommitTx = Nothing
      , version = 0
      , finalizedCommit = Nothing
      , finalizedDecommit = Nothing
      }
  -- testSnapshot with the pending commit of deposit 7 bound in; spelled out because a record
  -- update on the shared-field Snapshot type is ambiguous under DuplicateRecordFields.
  settleSnapshot :: Snapshot SimpleTx
  settleSnapshot =
    Snapshot
      { headId = testHeadId
      , version = 0
      , number = 1
      , confirmed = []
      , utxo = mempty
      , utxoToCommit = Just (utxoRef 9)
      , utxoToDecommit = mempty
      , depositTxId = Just 7
      , accumulator = Accumulator.buildFromUTxO @SimpleTx mempty
      , appliedAccumulator = Accumulator.buildFromUTxO @SimpleTx (utxoRef 9)
      }

-- Snapshot 2's leader among the three parties is bob ((2 - 1) mod 3 = 1).
reqSnSettleOutcome :: Integer -> Outcome SimpleTx
reqSnSettleOutcome depositTxId =
  update aliceEnv simpleLedger time0 settleState $
    receiveMessageFrom bob (ReqSn 0 2 [] Nothing (Just depositTxId))

-- Same-version decommit settlement: the confirmed snapshot (number 1, version 0) carries the
-- pending decommit of output 3, which 'settlingDecommit' spends output 1 for; output 2 stays
-- active. Deposit 7 is registered Active, so a request may try to claim it instead. A request for
-- snapshot 2 at the same version must carry 'settlingDecommit' again.
settlingDecommit :: SimpleTx
settlingDecommit = SimpleTx 4 (utxoRef 1) (utxoRef 3)

otherDecommit :: SimpleTx
otherDecommit = SimpleTx 5 (utxoRef 2) (utxoRef 4)

decommitSettleState :: NodeState SimpleTx
decommitSettleState =
  (inOpenState' threeParties chs){deposits = trackedFromPending (Map.fromList [(7, activeDeposit9)])}
 where
  chs =
    CoordinatedHeadState
      { localUTxO = utxoRef 2
      , allTxs = mempty
      , localTxs = mempty
      , confirmedSnapshot = ConfirmedSnapshot decommitSettleSnapshot (aggregate [])
      , seenSnapshot = LastSeenSnapshot 1
      , currentDepositTxId = Nothing
      , decommitTx = Just settlingDecommit
      , version = 0
      , finalizedCommit = Nothing
      , finalizedDecommit = Nothing
      }
  decommitSettleSnapshot :: Snapshot SimpleTx
  decommitSettleSnapshot =
    Snapshot
      { headId = testHeadId
      , version = 0
      , number = 1
      , confirmed = []
      , utxo = utxoRef 2
      , utxoToCommit = Nothing
      , utxoToDecommit = Just (utxoRef 3)
      , depositTxId = Nothing
      , accumulator = fst $ Accumulator.buildFromSnapshotUTxOs @SimpleTx (utxoRef 2) Nothing (Just (utxoRef 3))
      , appliedAccumulator = snd $ Accumulator.buildFromSnapshotUTxOs @SimpleTx (utxoRef 2) Nothing (Just (utxoRef 3))
      }

-- Snapshot 2's leader among the three parties is bob.
reqSnDecommitSettleOutcome :: Maybe SimpleTx -> Maybe Integer -> Outcome SimpleTx
reqSnDecommitSettleOutcome mDecommit mDeposit =
  update aliceEnv simpleLedger time0 decommitSettleState $
    receiveMessageFrom bob (ReqSn 0 2 [] mDecommit mDeposit)

-- Deposit disjointness: the confirmed snapshot (number 1, version 0, nothing pending) holds outputs
-- 1 and 2; deposit 7 is registered Active with the single output @d@. A request for snapshot 2
-- (bob leads) naming deposit 7 is signed iff @d@ is neither active nor created by a requested tx.
collisionState :: [SimpleTx] -> Integer -> NodeState SimpleTx
collisionState txs d =
  (inOpenState' threeParties chs){deposits = trackedFromPending (Map.fromList [(7, deposit)])}
 where
  -- Spelled out: a record update on the shared-field Deposit type is ambiguous
  -- under DuplicateRecordFields.
  deposit =
    Deposit
      { headId = testHeadId
      , deposited = utxoRef d
      , created = posixTime 0
      , deadline = posixTime 100
      , status = Active
      , depositSigners = mempty
      }
  chs =
    CoordinatedHeadState
      { localUTxO = headUTxO
      , allTxs = Map.fromList [(txId tx, tx) | tx <- txs]
      , localTxs = mempty
      , confirmedSnapshot = ConfirmedSnapshot headSnapshot (aggregate [])
      , seenSnapshot = LastSeenSnapshot 1
      , currentDepositTxId = Nothing
      , decommitTx = Nothing
      , version = 0
      , finalizedCommit = Nothing
      , finalizedDecommit = Nothing
      }
  headUTxO = utxoRef 1 <> utxoRef 2
  headSnapshot :: Snapshot SimpleTx
  headSnapshot =
    Snapshot
      { headId = testHeadId
      , version = 0
      , number = 1
      , confirmed = []
      , utxo = headUTxO
      , utxoToCommit = Nothing
      , utxoToDecommit = Nothing
      , depositTxId = Nothing
      , accumulator = Accumulator.buildFromUTxO @SimpleTx headUTxO
      , appliedAccumulator = Accumulator.buildFromUTxO @SimpleTx headUTxO
      }

-- The second transaction consumes the output of the first. Output 1 (active then spent) and
-- output 3 (created then spent) must both remain reserved for the collision check.
collisionTx1, collisionTx2 :: SimpleTx
collisionTx1 = SimpleTx 10 (utxoRef 1) (utxoRef 3)
collisionTx2 = SimpleTx 11 (utxoRef 3) (utxoRef 4)

reqSnCollisionOutcome :: [SimpleTx] -> Integer -> Outcome SimpleTx
reqSnCollisionOutcome txs d =
  update aliceEnv simpleLedger time0 (collisionState txs d) $
    receiveMessageFrom bob (ReqSn 0 2 (txId <$> txs) Nothing (Just 7))

-- ── deposit status on tick ───────────────────────────────────────────────────────────────────────────

-- An env with the two deposit periods set INDEPENDENTLY (whole seconds): 'depositPeriod' bounds
-- expiry, 'depositActivation' the Inactive->Active transition (#2802). The extracted
-- 'depositStatusRef' takes both, so the oracle can be checked against the node on configurations
-- where they differ - which is where a model collapsing them into one would diverge silently.
tickEnv :: Integer -> Integer -> Environment
tickEnv tDep tAct = aliceEnv{depositPeriod = fromInteger tDep, depositActivation = fromInteger tAct}

-- Open state holding one FRESH (Inactive) pending deposit with the given creation time and deadline.
depositState :: Integer -> Integer -> NodeState SimpleTx
depositState created deadline =
  (inOpenState threeParties)
    { deposits =
        trackedFromPending . Map.fromList $
          [
            ( 1
            , Deposit
                { headId = testHeadId
                , deposited = utxoRef 1
                , created = posixTime created
                , deadline = posixTime deadline
                , status = Inactive
                , depositSigners = mempty
                }
            )
          ]
    }

-- One REAL tick at time t (now = chainTime, so the node stays in sync) over the fresh deposit; the
-- resulting status is read off the emitted transition event (none = still Inactive).
realTickStatus :: Integer -> Integer -> Integer -> Integer -> Integer -> HsDepositStatus
realTickStatus created deadline tDep tAct t =
  case update (tickEnv tDep tAct) simpleLedger (posixTime t) (depositState created deadline) tick of
    Continue{stateChanges}
      | any isExpired stateChanges -> ExpiredS
      | any isActivated stateChanges -> ActiveS
      | otherwise -> InactiveS
    outcome -> Prelude.error $ "tick produced a non-Continue outcome: " <> show outcome
 where
  tick = ChainInput Tick{chainTime = posixTime t, chainPoint = 1}

  isExpired :: StateChanged SimpleTx -> Bool
  isExpired = \case
    DepositExpired{} -> True
    _ -> False

  isActivated :: StateChanged SimpleTx -> Bool
  isActivated = \case
    DepositActivated{} -> True
    _ -> False

-- ── ackSn collect/confirm ────────────────────────────────────────────────────────────────────────────

-- Index ↔ party ↔ signing key, positional in 'threeParties' (as everywhere in this module).
partySks :: [(Party, Secret (SigningKey HydraKey))]
partySks = [(alice, aliceSk), (bob, bobSk), (carol, carolSk)]

partySkAt :: Integer -> (Party, Secret (SigningKey HydraKey))
partySkAt i = case drop (fromInteger i) partySks of
  x : _ -> x
  [] -> Prelude.error "partySkAt: index out of range"

-- The in-flight round's snapshot (ŝ = 1 on v̂ = 0) and its real per-party signatures.
ackSnapshot :: Snapshot SimpleTx
ackSnapshot = testSnapshot 1 0 [] mempty

ackSigFor :: Integer -> (Party, Signature (Snapshot SimpleTx))
ackSigFor i = let (p, sk) = partySkAt i in (p, sign sk ackSnapshot)

-- Open state mid-round: the seen snapshot is in flight with the given parties' REAL signatures
-- already collected ('mkSeenSnapshot' caches the signable bytes the verification runs over).
ackState :: [(Party, Signature (Snapshot SimpleTx))] -> NodeState SimpleTx
ackState collected =
  inOpenState' threeParties $
    CoordinatedHeadState
      { localUTxO = mempty
      , allTxs = mempty
      , localTxs = mempty
      , confirmedSnapshot = InitialSnapshot testHeadId
      , seenSnapshot = mkSeenSnapshot ackSnapshot (Map.fromList collected)
      , currentDepositTxId = Nothing
      , decommitTx = Nothing
      , version = 0
      , finalizedCommit = Nothing
      , finalizedDecommit = Nothing
      }

-- Run the REAL handler on sender's (real-signature) AckSn over the given collected subset.
ackOutcome :: [Integer] -> Integer -> Outcome SimpleTx
ackOutcome signedIdxs senderIdx =
  update aliceEnv simpleLedger time0 (ackState (ackSigFor <$> signedIdxs)) $
    receiveMessageFrom sender (AckSn senderSig 1)
 where
  (sender, _) = partySkAt senderIdx
  (_, senderSig) = ackSigFor senderIdx

-- The already-signed reject direction: the node's SnapshotAlreadySigned require failure.
ackAlreadySigned :: Outcome SimpleTx -> Bool
ackAlreadySigned = \case
  Error (RequireFailed SnapshotAlreadySigned{}) -> True
  _ -> False

-- The round completes: SnapshotConfirmed is emitted (behind the real multisignature verification).
ackConfirms :: Outcome SimpleTx -> Bool
ackConfirms = \case
  Continue{stateChanges} -> any isConfirmed stateChanges
  _ -> False
 where
  isConfirmed :: StateChanged SimpleTx -> Bool
  isConfirmed = \case
    SnapshotConfirmed{} -> True
    _ -> False

-- Validator-only rejection (the crypto boundary): alice's COLLECTED signature is over garbage, and
-- carol's final ack completes the signer set, so the counting guards pass but the real aggregate
-- verification fails.
ackOutcomeCorrupt :: Outcome SimpleTx
ackOutcomeCorrupt =
  update aliceEnv simpleLedger time0 (ackState [corrupt, ackSigFor 1]) $
    receiveMessageFrom sender (AckSn senderSig 1)
 where
  corrupt = (alice, coerce (sign aliceSk ("garbage" :: ByteString)))
  (sender, _) = partySkAt 2
  (_, senderSig) = ackSigFor 2

ackInvalidMultisig :: Outcome SimpleTx -> Bool
ackInvalidMultisig = \case
  Error (RequireFailed InvalidMultisignature{}) -> True
  _ -> False

-- ── contest eligibility on a close observation ───────────────────────────────────────────────────────

-- Observe a close of snapshot s_c while our confirmed snapshot is S̄.s ('reqSnState' already builds
-- exactly the open state with a confirmed snapshot at a given number; version 0 here).
contestOutcome :: Integer -> Integer -> Outcome SimpleTx
contestOutcome sBar sc =
  update aliceEnv simpleLedger time0 (reqSnState 0 sBar) $
    observeTx
      OnCloseTx
        { headId = testHeadId
        , snapshotNumber = fromInteger sc
        , contestationDeadline = posixTime 1_000
        , signatures = mempty
        }

contestPosts :: Outcome SimpleTx -> Bool
contestPosts = \case
  Continue{effects} -> any isContest effects
  _ -> False
 where
  isContest :: Effect SimpleTx -> Bool
  isContest = \case
    OnChainEffect{postChainTx = ContestTx{}} -> True
    _ -> False

spec :: Spec
spec = parallel $ do
  describe "reqSn signing eligibility: extracted signEligibleRef vs the real onOpenNetworkReqSn" $ do
    it "anchor: an eligible ReqSn (v = v̂, s = ŝ + 1, sender leads s) is signed by the real node" $ do
      signEligibleRef 0 0 1 0 (leaderRef 2 1 0) `shouldBe` True
      reqSnAccepts (reqSnOutcome 0 0 0 1 alice) `shouldBe` True
    it "a wrong snapshot number is the node's ReqSnNumberInvalid" $
      reqSnOutcome 0 0 0 2 alice `shouldBe` Error (RequireFailed $ ReqSnNumberInvalid 2 0)
    it "a non-leader sender is the node's ReqSnNotLeader" $
      reqSnOutcome 0 0 0 1 bob `shouldBe` Error (RequireFailed $ ReqSnNotLeader 1 bob)
    it "a version mismatch WAITS (WaitOnSnapshotVersion), which is non-accept" $
      reqSnOutcome 0 0 1 1 alice `assertWait` WaitOnSnapshotVersion 1
    prop "signEligibleRef === real ReqSn accept/reject across (v, v̂, s, ŝ, sender)" $
      forAll (choose (0, 1)) $ \vHat ->
        forAll (choose (0, 2)) $ \v ->
          forAll (choose (0, 2)) $ \sHat ->
            forAll (choose (0, 4)) $ \s ->
              forAll (elements (zip [0 ..] threeParties)) $ \(i, sender) ->
                signEligibleRef v vHat s sHat (leaderRef 2 s i)
                  === reqSnAccepts (reqSnOutcome vHat sHat v s sender)

  describe "reqDec eligibility: extracted reqDecEligibleRef vs the real onOpenNetworkReqDec" $ do
    it "anchor: with nothing in flight the real node records the decommit" $ do
      reqDecEligibleRef NoCommitP False `shouldBe` True
      reqDecAccepts (reqDecOutcome NoCommitP False) `shouldBe` True
    it "a pending deposit (commit in flight) makes the real node WAIT (WaitOnUnresolvedCommit)" $
      reqDecOutcome CommitPendingP False
        `assertWait` WaitOnUnresolvedCommit{commitUTxO = reqDecDepositedUTxO}
    it "an in-flight decommit makes the real node WAIT (DecommitAlreadyInFlight)" $
      reqDecOutcome NoCommitP True
        `assertWait` WaitOnNotApplicableDecommitTx
          { notApplicableReason = DecommitAlreadyInFlight{otherDecommitTxId = 2}
          }
    -- The two cases that gave this differential its point: the reference says an expired or
    -- already-recovered commit does not block, and the node has to agree. A node that blocked on
    -- either would disagree here instead of being sanctioned by an oracle taking a Bool it chose.
    it "an expired commit blocks neither the reference nor the real node" $ do
      reqDecEligibleRef CommitExpiredP False `shouldBe` True
      reqDecAccepts (reqDecOutcome CommitExpiredP False) `shouldBe` True
    it "a commit that is already gone blocks neither" $ do
      reqDecEligibleRef CommitGoneP False `shouldBe` True
      reqDecAccepts (reqDecOutcome CommitGoneP False) `shouldBe` True
    prop "reqDecEligibleRef === real ReqDec accept/non-accept across (commit state, decommit?)" $
      \decommitInFlight ->
        conjoin
          [ counterexample (show commit) $
            reqDecEligibleRef commit decommitInFlight
              === reqDecAccepts (reqDecOutcome commit decommitInFlight)
          | commit <- [NoCommitP, CommitPendingP, CommitExpiredP, CommitGoneP]
          ]

  describe "accumulator capacity: extracted guards vs real HeadLogic" $ do
    let limit = fromIntegral Accumulator.maxAccumulatorSize
    it "uses the deployed setup's capacity and checks both alternative fanouts" $ do
      accumulatorCapacityRef `shouldBe` fromIntegral Accumulator.maxAccumulatorSize
      snapshotCapacityRef limit limit `shouldBe` True
      snapshotCapacityRef (limit + 1) limit `shouldBe` False
      snapshotCapacityRef limit (limit + 1) `shouldBe` False

    it "matches decommit admission at both ledger boundaries, before excluding outputs" $ do
      forM_ [(limit - 1, limit - 1, False, 2), (limit, limit - 1, False, 2), (limit - 1, limit, False, 2), (limit, limit, False, 1), (limit, limit, False, 0), (limit - 2, limit - 1, True, 1)] $ \(localCount, confirmedCount, localOnly, outputCount) -> do
        let inputRef = if localOnly then 0 else 1
            optimisticUTxO = utxoRef inputRef <> utxoRefs [2 .. localCount]
            confirmed = utxoRefs [1 .. confirmedCount]
            tx = SimpleTx 99 (utxoRef inputRef) (utxoRefs [100000 .. 99999 + outputCount])
            st = capacityState optimisticUTxO confirmed [] Nothing
            outcome = update aliceEnv simpleLedger time0 st (receiveMessageFrom bob $ ReqDec tx)
            confirmedAfter = confirmedCount - (if localOnly then 0 else 1) + outputCount
        reqDecAccepts outcome `shouldBe` decommitCapacityRef outputCount (localCount - 1 + outputCount) confirmedAfter

    it "matches pruning for capacity, ledger failure and held-output collisions" $ do
      forM_ [(limit - 1, False, False, True, False), (limit, False, False, True, False), (limit - 1, True, False, True, False), (limit - 1, False, True, True, False), (limit - 1, True, False, True, True), (3, False, False, False, False)] $ \(count, commit, decommit, applicable, collision) -> do
        let active = utxoRefs [1 .. count]
            reserved = utxoRef 90000
            mCommit = reserved <$ guard commit
            mDecommit = SimpleTx 98 mempty reserved <$ guard decommit
            outputs = if collision then reserved <> utxoRef 100001 else utxoRefs [100000, 100001]
            tx = SimpleTx 99 (utxoRef $ if applicable then 1 else 999999) outputs
            next = applyTxTo tx active
            st = capacityState next active [tx] mCommit
            request = ReqSn 0 1 [] mDecommit (7 <$ mCommit)
            pruned = aggregateState st $ update aliceEnv simpleLedger time0 st (receiveMessageFrom alice request)
            countOutputs :: UTxOType SimpleTx -> Integer
            countOutputs = fromIntegral . length . outputsOfUTxO @SimpleTx
            expected = pendingTxFitsRef applicable (not collision) (countOutputs $ next <> foldMap utxoFromTx mDecommit) (countOutputs $ next <> fold mCommit)
        let retained = case headState pruned of
              Open OpenState{coordinatedHeadState = CoordinatedHeadState{localTxs}} -> tx `elem` localTxs
              _ -> False
        retained `shouldBe` expected

  describe "reqSn incremental-action guards: extracted reqSn*Ref vs the real onOpenNetworkReqSn" $ do
    it "anchor: a deposit-only and a decommit-only request are both signed by the real node" $ do
      reqSnNotBothRef True False `shouldBe` True
      reqSnAccepts (reqSnIncActionOutcome Nothing (Just 7)) `shouldBe` True
      reqSnAccepts (reqSnIncActionOutcome (Just requestedDecommit) Nothing) `shouldBe` True
    it "carrying both a deposit and a decommit is the node's ReqSnBothCommitAndDecommit" $
      reqSnIncActionOutcome (Just requestedDecommit) (Just 7)
        `shouldBe` Error (RequireFailed ReqSnBothCommitAndDecommit{depositTxId = 7, decommitTxId = 1})
    prop "reqSnNotBothRef === real ReqSn accept/reject across (deposit?, decommit?)" $
      \hasDep hasDec ->
        reqSnNotBothRef hasDep hasDec
          === reqSnAccepts
            ( reqSnIncActionOutcome
                (if hasDec then Just requestedDecommit else Nothing)
                (if hasDep then Just 7 else Nothing)
            )
    it "a decommit producing no outputs is the node's ReqSnDecommitNoOutputs; the reference agrees" $ do
      reqSnDecommitOutputsRef 0 `shouldBe` False
      reqSnDecommitOutputsRef 1 `shouldBe` True
      reqSnIncActionOutcome (Just noOutputDecommit) Nothing
        `shouldBe` Error (RequireFailed ReqSnDecommitNoOutputs{decommitTxId = 3})
    it "anchor: settling the same-version pending commit with the bound deposit is signed by the real node" $ do
      reqSnDepositSettledRef True 7 7 `shouldBe` True
      reqSnAccepts (reqSnSettleOutcome 7) `shouldBe` True
    it "a look-alike deposit (same recorded UTxO, different tx-id) is the node's ReqSnCommitNotSettled" $ do
      reqSnDepositSettledRef True 7 8 `shouldBe` False
      reqSnSettleOutcome 8 `shouldBe` Error (RequireFailed ReqSnCommitNotSettled)
    prop "reqSnDepositSettledRef === real same-version settlement across the registered deposits" $
      forAll (elements [7, 8]) $ \d ->
        reqSnDepositSettledRef True 7 d === reqSnAccepts (reqSnSettleOutcome d)
    it "anchor: carrying the same-version settling decommit again is signed by the real node" $ do
      reqSnDecommitSettledRef True True `shouldBe` True
      reqSnAccepts (reqSnDecommitSettleOutcome (Just settlingDecommit) Nothing) `shouldBe` True
    it "dropping the settling decommit is the node's ReqSnDecommitNotSettled" $ do
      reqSnDecommitSettledRef False False `shouldBe` False
      reqSnDecommitSettleOutcome Nothing Nothing `shouldBe` Error (RequireFailed ReqSnDecommitNotSettled)
    it "claiming a deposit in place of the settling decommit is the node's ReqSnDecommitNotSettled" $
      reqSnDecommitSettleOutcome Nothing (Just 7) `shouldBe` Error (RequireFailed ReqSnDecommitNotSettled)
    it "another decommit in its place is the node's ReqSnDecommitNotSettled" $ do
      reqSnDecommitSettledRef True False `shouldBe` False
      reqSnDecommitSettleOutcome (Just otherDecommit) Nothing `shouldBe` Error (RequireFailed ReqSnDecommitNotSettled)
    prop "reqSnDecommitSettledRef === real same-version decommit settlement across requested decommits" $
      forAll (elements [Nothing, Just settlingDecommit, Just otherDecommit]) $ \mDecommit ->
        reqSnDecommitSettledRef (isJust mDecommit) (mDecommit == Just settlingDecommit)
          === reqSnAccepts (reqSnDecommitSettleOutcome mDecommit Nothing)
    it "a deposit re-using an output already in the head is the node's ReqSnDepositOutputsHeld" $ do
      reqSnDepositDisjointRef [1, 2] [] [1] `shouldBe` False
      reqSnCollisionOutcome [] 1 `shouldBe` Error (RequireFailed ReqSnDepositOutputsHeld{depositTxId = 7})
    it "rejects a deposit naming an active output spent by the request" $ do
      reqSnDepositDisjointRef [1, 2] [3] [1] `shouldBe` False
      reqSnCollisionOutcome [collisionTx1] 1 `shouldBe` Error (RequireFailed ReqSnDepositOutputsHeld{depositTxId = 7})
    it "rejects a deposit naming an output created and spent within the request" $ do
      reqSnDepositDisjointRef [1, 2] [3, 4] [3] `shouldBe` False
      reqSnCollisionOutcome [collisionTx1, collisionTx2] 3 `shouldBe` Error (RequireFailed ReqSnDepositOutputsHeld{depositTxId = 7})
    prop "reqSnDepositDisjointRef === real ReqSn accept/reject across deposited and requested outputs" $
      forAll (elements [([], []), ([collisionTx1], [3]), ([collisionTx1, collisionTx2], [3, 4])]) $ \(txs, created) ->
        forAll (elements [1, 2, 3, 4, 5]) $ \d ->
          reqSnDepositDisjointRef [1, 2] created [d] === reqSnAccepts (reqSnCollisionOutcome txs d)

  describe "deposit status on tick: extracted depositStatusRef vs the real deposit transition" $ do
    -- The same boundary points the extracted checker pins, now against the real node.
    it "Inactive before created + T_activate (both)" $ do
      depositStatusRef 0 100 10 10 5 `shouldBe` InactiveS
      realTickStatus 0 100 10 10 5 `shouldBe` InactiveS
    it "still Inactive AT created + T_activate (strictly-greater boundary, both)" $ do
      depositStatusRef 0 100 10 10 10 `shouldBe` InactiveS
      realTickStatus 0 100 10 10 10 `shouldBe` InactiveS
    it "Active once t > created + T_activate (both)" $ do
      depositStatusRef 0 100 10 10 15 `shouldBe` ActiveS
      realTickStatus 0 100 10 10 15 `shouldBe` ActiveS
    it "still Active AT deadline − T_deposit (not yet expired, both)" $ do
      depositStatusRef 0 100 10 10 90 `shouldBe` ActiveS
      realTickStatus 0 100 10 10 90 `shouldBe` ActiveS
    it "Expired once t > deadline − T_deposit (both)" $ do
      depositStatusRef 0 100 10 10 95 `shouldBe` ExpiredS
      realTickStatus 0 100 10 10 95 `shouldBe` ExpiredS
    -- The activation period alone decides the Inactive->Active boundary: with a short activation and
    -- a long expiry period, a deposit is Active well before `deadline - T_deposit`. A model using one
    -- period for both would put this boundary an arbitrary distance away, and no test that held the
    -- two equal could see it.
    it "the activation boundary follows T_activate, not T_deposit (both)" $ do
      depositStatusRef 0 1000 500 10 20 `shouldBe` ActiveS
      realTickStatus 0 1000 500 10 20 `shouldBe` ActiveS
      depositStatusRef 0 1000 500 100 20 `shouldBe` InactiveS
      realTickStatus 0 1000 500 100 20 `shouldBe` InactiveS
    prop "depositStatusRef === real tick status transition (independent periods, incl. boundaries)" $
      forAll (choose (0, 3)) $ \created ->
        forAll (choose (1, 3)) $ \tDep ->
          forAll (choose (1, 4)) $ \tAct ->
            forAll (choose (0, 4)) $ \slack ->
              let deadline = created + 2 * tDep + tAct + slack
               in forAll (choose (0, deadline + tDep + 1)) $ \t ->
                    depositStatusRef created deadline tDep tAct t
                      === realTickStatus created deadline tDep tAct t

  describe "ackSn collect/confirm: extracted notAlreadySignedRef/allSignedRef vs the real onOpenNetworkAckSn" $ do
    it "anchor: a fresh, non-final ack is collected (neither already-signed nor confirmed)" $ do
      notAlreadySignedRef [0] 1 `shouldBe` True
      allSignedRef 3 [1, 0] `shouldBe` False
      ackAlreadySigned (ackOutcome [0] 1) `shouldBe` False
      ackConfirms (ackOutcome [0] 1) `shouldBe` False
    it "anchor: the final ack CONFIRMS (real signatures aggregated in order and verified)" $ do
      allSignedRef 3 [2, 0, 1] `shouldBe` True
      ackConfirms (ackOutcome [0, 1] 2) `shouldBe` True
    it "a duplicate ack is the node's SnapshotAlreadySigned" $ do
      notAlreadySignedRef [0, 1] 1 `shouldBe` False
      ackAlreadySigned (ackOutcome [0, 1] 1) `shouldBe` True
    prop "notAlreadySignedRef === real not-already-signed across (signed subset, sender)" $
      forAll (sublistOf [0, 1, 2]) $ \signedIdxs ->
        forAll (elements [0, 1, 2]) $ \senderIdx ->
          notAlreadySignedRef signedIdxs senderIdx
            === not (ackAlreadySigned (ackOutcome signedIdxs senderIdx))
    prop "composed: the ack CONFIRMS iff the sender is fresh AND completes the n-of-n signer set" $
      forAll (sublistOf [0, 1, 2]) $ \signedIdxs ->
        forAll (elements [0, 1, 2]) $ \senderIdx ->
          (notAlreadySignedRef signedIdxs senderIdx && allSignedRef 3 (senderIdx : signedIdxs))
            === ackConfirms (ackOutcome signedIdxs senderIdx)
    it "scope: a corrupt collected signature fails the real multisignature verification (the counting reference alone would accept)" $ do
      allSignedRef 3 [2, 0, 1] `shouldBe` True
      ackInvalidMultisig ackOutcomeCorrupt `shouldBe` True

  describe "contest eligibility: extracted contestEligibleRef vs the real onOpenChainCloseTx" $ do
    it "anchor: a newer confirmed snapshot posts a ContestTx" $ do
      contestEligibleRef 1 0 `shouldBe` True
      contestPosts (contestOutcome 1 0) `shouldBe` True
    it "an equal snapshot number does NOT contest (strictly-greater boundary)" $ do
      contestEligibleRef 1 1 `shouldBe` False
      contestPosts (contestOutcome 1 1) `shouldBe` False
    prop "contestEligibleRef === real contest re-post across (S̄.s, s_c)" $
      forAll (choose (0, 2)) $ \sBar ->
        forAll (choose (0, 3)) $ \sc ->
          contestEligibleRef sBar sc === contestPosts (contestOutcome sBar sc)
