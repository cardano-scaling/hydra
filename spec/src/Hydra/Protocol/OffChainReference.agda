-- Executable, decidable reference for the OFF-CHAIN HeadLogic decisions (the §6 figure).
--
-- Off-chain analog of `Reference.agda`: kept self-contained over `Agda.Builtin` types so MAlonzo
-- extracts it to clean Haskell, which an off-chain differential test runs as a second oracle against
-- `Hydra.HeadLogic`. (See `Reference.agda`'s header for why the imports stay minimal: Prelude/OffChain
-- and stdlib do not extract / balloon the generated tree.)
--
-- Decisions covered (off-chain differential), one decidable function per handler guard: the
-- deposit-status transition of the §6 `tick` handler (`depositStatusRef`), the reqSn
-- signing-eligibility and reqDec eligibility checks (`signEligibleRef`/`reqDecEligibleRef`, the
-- latter over the four-case `PendingCommitᶜ` rather than a Bool, so WHICH commits block a decommit
-- is decided here and not by whoever projects the node state), the
-- reqSn incremental-action guards (`reqSnNotBothRef`/`reqSnDecommitOutputsRef`/
-- `reqSnDepositSettledRef`/`reqSnDecommitSettledRef`/`reqSnDepositDisjointRef`), the ackSn
-- no-double-sign and all-signed guards
-- (`notAlreadySignedRef`/`allSignedRef`), the close/contest eligibility gate
-- (`contestEligibleRef`), and round-robin leader selection (`leaderRef`).
-- Interpreter configuration supplies transaction application, signing and verification
-- as functions. Their availability is not a protocol guard; these reference decisions
-- depend on the supplied protocol inputs and primitive results.
-- `reqTxOutcomeRef` additionally models terminal outcomes and ordered change/effect tags for one
-- reqTx attempt in the bounded domain documented beside its definition.
-- The Haskell retry-window search and settlement/rollback sequences are separate
-- integration checks. This reference has no scheduler, chain history or restart
-- semantics; agreement with it does not establish progress or rollback safety.
-- Payload evaluation, the coordinated runtime's record layout and Haskell field
-- strictness are outside this projection too.
-- Haskell serialization tests cover the current checkpoint layouts. Historical
-- checkpoint compatibility is unsupported and is not modeled by this reference.
module Hydra.Protocol.OffChainReference where

open import Agda.Builtin.Bool
open import Agda.Builtin.Nat
open import Agda.Builtin.List
open import Agda.Builtin.Maybe using (Maybe; just; nothing)
open import Agda.Builtin.Equality using (_≡_; refl)

-- ── boundary types, bound to clean Haskell at extraction ──────────────────────────────────

-- Deposit lifecycle status (§6 `depositObj.status` / the 𝒟 registry).
data DepositStatusᶜ : Set where
  inactiveᶜ activeᶜ expiredᶜ : DepositStatusᶜ
{-# FOREIGN GHC data HsDepositStatus = InactiveS | ActiveS | ExpiredS deriving (Eq, Show) #-}
{-# COMPILE GHC DepositStatusᶜ = data HsDepositStatus (InactiveS | ActiveS | ExpiredS) #-}

-- ── small helper ──────────────────────────────────────────────────────────────────────────

if_then_else_ : {A : Set} → Bool → A → A → A
if true  then x else _ = x
if false then _ else y = y

-- ── the decidable decision ──────────────────────────────────────────────────────────────────

-- The §6 `tick` deposit-status decision for one deposit object, as a pure function of times (all
-- POSIXTime; Nat truncated subtraction, matching the on-chain Reference's time arithmetic):
--   on (tick, t):  if  t > deadline − T_deposit     then Expired
--                  else if t > created + T_activate then Active
--                  else Inactive
-- T_deposit (expiry) and T_activate (activation) are the node's `depositPeriod` and
-- `depositActivation`, which are configured independently, so they are separate arguments here.
-- (`_<_`/`_-_`/`_+_` are the `Agda.Builtin.Nat` Bool-valued / arithmetic builtins; `t > x` is `x < t`.)
depositStatusRef : Nat → Nat → Nat → Nat → Nat → DepositStatusᶜ
depositStatusRef created deadline tDeposit tActivation t =
  if (deadline - tDeposit) < t then expiredᶜ
  else if (created + tActivation) < t then activeᶜ
  else inactiveᶜ

infixr 6 _&&_
_&&_ : Bool → Bool → Bool
true  && b = b
false && _ = false

-- The §6 reqSn signing-eligibility check (`v = v̂ ∧ s = ŝ + 1 ∧ leader(s) = j`), as a pure
-- decision over the version/number inputs with the leader test resolved to a Bool by the caller
-- (the leader function needs the party set, supplied Haskell-side). `_==_` is the
-- `Agda.Builtin.Nat` Bool equality.
--
-- `true` means the party goes on to sign, which is what the differential compares. It does NOT say
-- which outcome a `false` produces: the node splits these three conjuncts across two outcome kinds.
-- An invalid number or leader rejects the request. A different version waits:
-- a follower can receive ReqSn before observing the increment/decrement that
-- advances its version. The figure preserves that distinction.
signEligibleRef : Nat → Nat → Nat → Nat → Bool → Bool
signEligibleRef v vHat s sHat leaderOk = (v == vHat) && ((s == suc sHat) && leaderOk)

infixr 5 _||_
_||_ : Bool → Bool → Bool
true  || _ = true
false || b = b

not : Bool → Bool
not true  = false
not false = true

-- List membership for the signature-accumulator (Σ̂) checks.
elemᵇ : Nat → List Nat → Bool
elemᵇ _ []       = false
elemᵇ x (y ∷ ys) = (x == y) || elemᵇ x ys

-- The state of the head's recorded pending commit: the node's `currentDepositTxId` together with
-- the status of the deposit it names. Four cases rather than one Bool, because the difference
-- between them is exactly what decides whether a commit holds a decommit back, and a Bool leaves
-- that decision to whoever computes it.
data PendingCommitᶜ : Set where
  noCommitᶜ      : PendingCommitᶜ   -- no deposit id is recorded
  commitPendingᶜ : PendingCommitᶜ   -- recorded, and the deposit is Inactive or Active
  commitExpiredᶜ : PendingCommitᶜ   -- recorded, and the deposit has Expired
  commitGoneᶜ    : PendingCommitᶜ   -- recorded, but no such deposit is registered (recovered)
{-# FOREIGN GHC data HsPendingCommit = NoCommitP | CommitPendingP | CommitExpiredP | CommitGoneP
                   deriving (Eq, Show) #-}
{-# COMPILE GHC PendingCommitᶜ = data HsPendingCommit (NoCommitP | CommitPendingP | CommitExpiredP | CommitGoneP) #-}

-- Whether a recorded pending commit is one the head can still settle, which is the `U_α ≠ ∅` a
-- decommit has to wait behind. Only a registered, unexpired deposit is: an expired one is
-- unclaimable and a recovered one is gone, and neither is reachable by any later increment.
--
-- This distinction is load-bearing rather than pedantic. The node clears `currentDepositTxId` on
-- neither expiry nor recovery (`DepositExpired` keeps the deposit so it can still be recovered,
-- `DepositRecovered` only drops the map entry), so a decision that read that field alone would
-- block every later decommit on a commit that can never settle.
commitBlocksᵇ : PendingCommitᶜ → Bool
commitBlocksᵇ commitPendingᶜ = true
commitBlocksᵇ noCommitᶜ      = false
commitBlocksᵇ commitExpiredᶜ = false
commitBlocksᵇ commitGoneᶜ    = false

-- reqDec eligibility (the §6 `wait U_α = ∅ ∧ tx_ω = ⊥`): neither a settleable commit nor a decommit
-- in flight.
reqDecEligibleRef : PendingCommitᶜ → Bool → Bool   -- (pending commit, decommitInFlight)
reqDecEligibleRef commit decommit = not (commitBlocksᵇ commit) && not decommit

-- reqSn incremental-action exclusivity (the §6 `require tx_ω = ⊥ ∨ tx_α = ⊥`, node
-- `ReqSnBothCommitAndDecommit`): a snapshot request may carry a commit (deposit) or a decommit,
-- never both - close and fanout express a single incremental action, so a snapshot settling both
-- would be unclosable.
reqSnNotBothRef : Bool → Bool → Bool   -- (hasDeposit, hasDecommit)
reqSnNotBothRef hasDep hasDec = not (hasDep && hasDec)

-- reqSn decommit-materializes-outputs (node `ReqSnDecommitNoOutputs`): a requested decommit must
-- produce at least one output - the decrement validator materializes the decommit outputs and
-- requires one, so a no-output decommit could never settle on-chain and would be re-proposed by
-- every later snapshot. (`0 < n` is the Agda.Builtin Bool-valued `_<_`.)
reqSnDecommitOutputsRef : Nat → Bool   -- number of outputs the requested decommit produces
reqSnDecommitOutputsRef n = 0 < n

-- reqSn same-version deposit settlement (node `waitForDeposit`, the `ReqSnCommitNotSettled`
-- require): when the request is at the same version as the confirmed snapshot and that snapshot
-- carries a pending commit, the requested deposit must be the same deposit, matched by identity
-- (deposit tx-id, `confDepositTxId == Just depositTxId`) on top of content: two deposits can record
-- the same UTxO, and only the one bound into the confirmed snapshot's κ# is the pending commit
-- being settled. The tx-ids are supplied as deterministic Integer encodings (as the on-chain
-- reference's `refCodeOf`); `contentOk` is the caller-resolved `confUTxOToCommit == Just deposited`.
reqSnDepositSettledRef : Bool → Nat → Nat → Bool   -- (contentOk, confirmed dep tx-id, requested)
reqSnDepositSettledRef contentOk confDep reqDep = contentOk && (confDep == reqDep)

-- reqSn same-version decommit settlement (node `requireApplicableDecommitTx`, the
-- `ReqSnDecommitNotSettled` require): when the request is at the same version as the confirmed
-- snapshot and that snapshot carries a pending decommit, the request must carry a decommit with the
-- same outputs. A settling decommit is never dropped - its decrement is posted again with every
-- snapshot carrying it, and a leader stops carrying it only at the bumped version - so a request
-- without one is rejected like one with another decommit (or with a deposit in its place, which
-- carries no decommit either). `contentOk` is the caller-resolved
-- `confUTxOToDecommit == Just (utxoFromTx decommitTx)`, false when no decommit is requested.
reqSnDecommitSettledRef : Bool → Bool → Bool   -- (hasDecommit, contentOk)
reqSnDecommitSettledRef hasDec contentOk = hasDec && contentOk

-- reqSn deposit disjointness (the §6 `require U_α ∩ U_active = ∅ ∧ U_α ∩ outputs(Treq) = ∅`,
-- node `absorbable` / `ReqSnDepositOutputsHeld`). Deposit output names are chosen by the depositor,
-- so they must be disjoint from both the active ledger and ALL outputs the request creates,
-- including ones a later requested transaction spends. Checking only the final UTxO set would
-- miss consumed names on either side. The three sets are lists of deterministic Nat encodings
-- of their TxIns.
disjointᵇ : List Nat → List Nat → Bool
disjointᵇ []       _  = true
disjointᵇ (x ∷ xs) ys = not (elemᵇ x ys) && disjointᵇ xs ys
reqSnDepositDisjointRef : List Nat → List Nat → List Nat → Bool   -- (active, created, deposit TxIns)
reqSnDepositDisjointRef active created deposit = disjointᵇ deposit active && disjointᵇ deposit created

-- ackSn-collect (the §6 `require (j,·) ∉ Σ̂`): sender j has not already signed this round.
notAlreadySignedRef : List Nat → Nat → Bool   -- (Σ̂ signer indices, j)
notAlreadySignedRef signers j = not (elemᵇ j signers)

-- ackSn-confirm (the §6 `if ∀ k ∈ [1..n] : (k,·) ∈ Σ̂`): every party index below n has signed (n-of-n).
allBelowᵇ : Nat → List Nat → Bool
allBelowᵇ zero    _       = true
allBelowᵇ (suc k) signers = elemᵇ k signers && allBelowᵇ k signers
allSignedRef : Nat → List Nat → Bool     -- (n, Σ̂ signer indices)
allSignedRef n signers = allBelowᵇ n signers

-- Contest re-post (the §6 `if S̄.s > s_c`): our confirmed snapshot is newer than the closed/contested one.
contestEligibleRef : Nat → Nat → Bool    -- (S̄.s, s_c)
contestEligibleRef sBar sc = sc < sBar

modSuc : Nat → Nat → Nat   -- modSuc a b = a mod (suc b), via the Agda.Builtin `mod-helper` primitive
modSuc a b = mod-helper 0 b a b

-- Round-robin leader, matching the node's `isLeader` (HeadLogic.hs): for `suc m` parties and snapshot
-- number sn, the party at 0-based index i is the leader iff (sn - 1) mod (suc m) == i.
--
-- Written `(sn + m) mod (suc m)` rather than `(sn - 1) mod (suc m)` so it agrees with the node at
-- EVERY sn, including 0. The node computes `(fromIntegral sn - 1) mod length parties` over signed
-- Int, so at sn = 0 it asks for `(-1) mod n`, which Haskell returns as n - 1 = m; Agda's `_-_` on ℕ
-- truncates to 0 instead, which would name party 0 and make the oracle confidently disagree with
-- the implementation on a reachable input (a ReqSn can carry sn = 0). Adding m is the same residue
-- as subtracting 1 for every sn ≥ 1, and yields m at sn = 0.
leaderRef : Nat → Nat → Nat → Bool   -- (m where #parties = suc m, sn, party index i)
leaderRef m sn i = modSuc (sn + m) m == i

-- A complete outcome shape for a bounded reqTx attempt, rather than an acceptance Bool.
-- The domain has no deposits or decommit, no pending local transactions, and a local ledger equal
-- to the settled confirmed ledger. Transaction outputs have fresh names. A successful application
-- therefore supplies a requestable tx.
-- Applicability is the ledger primitive's answer; leader selection remains a decision of this model.
-- Transaction/UTxO payloads, collision checks, and retry scheduling remain outside this projection.
data ReqTxTerminalᶜ : Set where
  reqTxFinishedᶜ reqTxWaitingᶜ : ReqTxTerminalᶜ
{-# FOREIGN GHC data HsReqTxTerminal = ReqTxFinished | ReqTxWaiting deriving (Eq, Show) #-}
{-# COMPILE GHC ReqTxTerminalᶜ = data HsReqTxTerminal (ReqTxFinished | ReqTxWaiting) #-}

data ReqTxChangeᶜ : Set where
  reqTxReceivedᶜ reqTxAppliedᶜ reqTxInvalidᶜ reqTxSnapshotDecidedᶜ : ReqTxChangeᶜ
{-# FOREIGN GHC data HsReqTxChange = ReqTxReceived | ReqTxApplied | ReqTxInvalid | ReqTxSnapshotDecided
                   deriving (Eq, Show) #-}
{-# COMPILE GHC ReqTxChangeᶜ = data HsReqTxChange (ReqTxReceived | ReqTxApplied | ReqTxInvalid | ReqTxSnapshotDecided) #-}

data ReqTxEffectᶜ : Set where
  reqTxRequestSnapshotᶜ : ReqTxEffectᶜ
{-# FOREIGN GHC data HsReqTxEffect = ReqTxRequestSnapshot deriving (Eq, Show) #-}
{-# COMPILE GHC ReqTxEffectᶜ = data HsReqTxEffect (ReqTxRequestSnapshot) #-}

record ReqTxOutcomeᶜ : Set where
  constructor reqTxOutcomeᶜ
  field
    reqTxTerminalᶜ : ReqTxTerminalᶜ
    reqTxChangesᶜ : List ReqTxChangeᶜ
    reqTxEffectsᶜ : List ReqTxEffectᶜ
{-# FOREIGN GHC data HsReqTxOutcome = HsReqTxOutcome
                   { reqTxTerminal :: HsReqTxTerminal
                   , reqTxChanges :: [HsReqTxChange]
                   , reqTxEffects :: [HsReqTxEffect]
                   } deriving (Eq, Show) #-}
{-# COMPILE GHC ReqTxOutcomeᶜ = data HsReqTxOutcome (HsReqTxOutcome) #-}

-- Domain: no configured user policy. Policy admission is outside these equations.
-- Inputs: ledger applicability, remaining TTL, snapshot in flight, party count minus one,
-- next snapshot number, and this party's zero-based index. No Error outcome is reachable here:
-- exhausted TTL records an invalid transaction and completes normally.
reqTxOutcomeRef : Bool → Nat → Bool → Nat → Nat → Nat → ReqTxOutcomeᶜ
reqTxOutcomeRef false zero _ _ _ _ =
  reqTxOutcomeᶜ reqTxFinishedᶜ (reqTxReceivedᶜ ∷ reqTxInvalidᶜ ∷ []) []
reqTxOutcomeRef false (suc _) _ _ _ _ =
  reqTxOutcomeᶜ reqTxWaitingᶜ (reqTxReceivedᶜ ∷ []) []
reqTxOutcomeRef true _ inFlight m nextSn partyIndex =
  if not inFlight && leaderRef m nextSn partyIndex then
    reqTxOutcomeᶜ reqTxFinishedᶜ
      (reqTxReceivedᶜ ∷ reqTxAppliedᶜ ∷ reqTxSnapshotDecidedᶜ ∷ []) (reqTxRequestSnapshotᶜ ∷ [])
  else
    reqTxOutcomeᶜ reqTxFinishedᶜ (reqTxReceivedᶜ ∷ reqTxAppliedᶜ ∷ []) []

-- ══ extraction surface: the stable Haskell names ═══════════════════════════════════════════════
-- See `Reference.agda`'s section of the same name: MAlonzo's mangled names carry a definition-order
-- index that any additive edit above renumbers, so the shim binds these fixed names instead. Every
-- decision here is already FFI-translatable (Nat/Bool/List/DepositStatusᶜ), hence no wrappers.

{-# COMPILE GHC depositStatusRef        as hsDepositStatusRef        #-}
{-# COMPILE GHC signEligibleRef         as hsSignEligibleRef         #-}
{-# COMPILE GHC reqDecEligibleRef       as hsReqDecEligibleRef       #-}
{-# COMPILE GHC reqSnNotBothRef         as hsReqSnNotBothRef         #-}
{-# COMPILE GHC reqSnDecommitOutputsRef as hsReqSnDecommitOutputsRef #-}
{-# COMPILE GHC reqSnDepositSettledRef  as hsReqSnDepositSettledRef  #-}
{-# COMPILE GHC reqSnDecommitSettledRef as hsReqSnDecommitSettledRef #-}
{-# COMPILE GHC reqSnDepositDisjointRef as hsReqSnDepositDisjointRef #-}
{-# COMPILE GHC notAlreadySignedRef     as hsNotAlreadySignedRef     #-}
{-# COMPILE GHC allSignedRef            as hsAllSignedRef            #-}
{-# COMPILE GHC contestEligibleRef      as hsContestEligibleRef      #-}
{-# COMPILE GHC leaderRef               as hsLeaderRef               #-}
{-# COMPILE GHC reqTxOutcomeRef         as hsReqTxOutcomeRef         #-}

-- Bounded snapshot outcomes use named terminals, reasons, changes and effects.
-- Domain: no incremental actions, fresh output names, bounded accumulators and
-- three authenticated parties. Payload validity, reconciliation, chain progress
-- and retry scheduling are checked separately; this model does not prove them.
data SnapshotPhaseᶜ : Set where
  neverSeenᶜ requestPendingᶜ collectingSignaturesᶜ lastConfirmedᶜ : SnapshotPhaseᶜ
{-# FOREIGN GHC data HsSnapshotPhase = NeverSeen | RequestPending | CollectingSignatures | LastConfirmed
                   deriving (Eq, Show, Enum, Bounded) #-}
{-# COMPILE GHC SnapshotPhaseᶜ = data HsSnapshotPhase (NeverSeen | RequestPending | CollectingSignatures | LastConfirmed) #-}

data SnapshotChangeᶜ : Set where
  recordSignatureᶜ confirmSnapshotᶜ decideNextSnapshotᶜ recordSnapshotᶜ : SnapshotChangeᶜ
{-# FOREIGN GHC data HsSnapshotChange = RecordSignature | ConfirmSnapshot | DecideNextSnapshot | RecordSnapshot
                   deriving (Eq, Show) #-}
{-# COMPILE GHC SnapshotChangeᶜ = data HsSnapshotChange (RecordSignature | ConfirmSnapshot | DecideNextSnapshot | RecordSnapshot) #-}

data SnapshotEffectᶜ : Set where
  sendAcknowledgementᶜ sendSnapshotRequestᶜ : SnapshotEffectᶜ
{-# FOREIGN GHC data HsSnapshotEffect = SendAcknowledgement | SendSnapshotRequest deriving (Eq, Show) #-}
{-# COMPILE GHC SnapshotEffectᶜ = data HsSnapshotEffect (SendAcknowledgement | SendSnapshotRequest) #-}

data SnapshotWaitᶜ : Set where
  previousUnconfirmedᶜ versionMismatchᶜ missingTransactionsᶜ snapshotNotSeenᶜ : SnapshotWaitᶜ
{-# FOREIGN GHC data HsSnapshotWait = PreviousUnconfirmed | VersionMismatch | MissingTransactions | SnapshotNotSeen
                   deriving (Eq, Show) #-}
{-# COMPILE GHC SnapshotWaitᶜ = data HsSnapshotWait (PreviousUnconfirmed | VersionMismatch | MissingTransactions | SnapshotNotSeen) #-}

data SnapshotRejectionᶜ : Set where
  invalidNumberᶜ notLeaderᶜ transactionDoesNotApplyᶜ alreadySignedᶜ invalidSignatureSetᶜ : SnapshotRejectionᶜ
{-# FOREIGN GHC data HsSnapshotRejection = InvalidNumber | NotLeader | TransactionDoesNotApply | AlreadySigned | InvalidSignatureSet
                   deriving (Eq, Show) #-}
{-# COMPILE GHC SnapshotRejectionᶜ = data HsSnapshotRejection (InvalidNumber | NotLeader | TransactionDoesNotApply | AlreadySigned | InvalidSignatureSet) #-}

data SnapshotOutcomeᶜ : Set where
  snapshotCompletedᶜ : List SnapshotChangeᶜ → List SnapshotEffectᶜ → SnapshotOutcomeᶜ
  snapshotWaitingᶜ : SnapshotWaitᶜ → SnapshotOutcomeᶜ
  snapshotRejectedᶜ : SnapshotRejectionᶜ → SnapshotOutcomeᶜ
{-# FOREIGN GHC data HsSnapshotOutcome
                   = SnapshotCompleted [HsSnapshotChange] [HsSnapshotEffect]
                   | SnapshotWaiting HsSnapshotWait
                   | SnapshotRejected HsSnapshotRejection
                   deriving (Eq, Show) #-}
{-# COMPILE GHC SnapshotOutcomeᶜ = data HsSnapshotOutcome (SnapshotCompleted | SnapshotWaiting | SnapshotRejected) #-}

-- Haskell snapshot construction uses the applied UTxO, resolved incremental
-- sets and ordered transactions; the request supplies its number and deposit ID.
-- Record bindings preserve the local/requested version check below. Snapshot
-- payloads are outside this outcome projection.
reqSnOutcomeRef : Nat → Nat → Nat → Nat → Nat → Nat → Nat → Nat → Bool → SnapshotOutcomeᶜ
reqSnOutcomeRef seen confirmed localVersion requestedVersion sn m sender missing applicable =
  if not (sn == suc seen) then snapshotRejectedᶜ invalidNumberᶜ
  else if not (leaderRef m sn sender) then snapshotRejectedᶜ notLeaderᶜ
  else if not (confirmed == seen) then snapshotWaitingᶜ previousUnconfirmedᶜ
  else if not (localVersion == requestedVersion) then snapshotWaitingᶜ versionMismatchᶜ
  else if 0 < missing then snapshotWaitingᶜ missingTransactionsᶜ
  else if not applicable then snapshotRejectedᶜ transactionDoesNotApplyᶜ
  else snapshotCompletedᶜ (recordSnapshotᶜ ∷ []) (sendAcknowledgementᶜ ∷ [])

isLastConfirmed : SnapshotPhaseᶜ → Bool
isLastConfirmed lastConfirmedᶜ = true
isLastConfirmed _ = false

isCollecting : SnapshotPhaseᶜ → Bool
isCollecting collectingSignaturesᶜ = true
isCollecting _ = false

-- Partial collection records the signature once. Invalid final
-- verification discards this input's tentative signature, not earlier inputs.
-- `verifies` projects the Haskell primitive's Right () to true; both
-- VerificationError cases project to false. Error details do not affect this transition.
-- AckSn effect payloads use the open Head's identity and parameters and the
-- verified snapshot/signatures; only the next leader selects a chained request,
-- using the state after confirmation.
-- Record bindings and effect payload fields are outside this outcome projection.
ackSnOutcomeRef : SnapshotPhaseᶜ → Nat → Nat → List Nat → Nat → Nat → Bool → Bool → Nat → SnapshotOutcomeᶜ
ackSnOutcomeRef phase seen sn signers sender m verifies useful localParty =
  if not ((sn == seen) || (sn == suc seen)) then snapshotRejectedᶜ invalidNumberᶜ
  else if isLastConfirmed phase && (sn == seen) then snapshotCompletedᶜ [] []
  else if not (isCollecting phase && (sn == seen)) then snapshotWaitingᶜ snapshotNotSeenᶜ
  else if elemᵇ sender signers then snapshotRejectedᶜ alreadySignedᶜ
  else if not (allSignedRef (suc m) (sender ∷ signers)) then
    snapshotCompletedᶜ (recordSignatureᶜ ∷ []) []
  else if not verifies then snapshotRejectedᶜ invalidSignatureSetᶜ
  else if leaderRef m (suc sn) localParty && useful then
    snapshotCompletedᶜ (recordSignatureᶜ ∷ confirmSnapshotᶜ ∷ decideNextSnapshotᶜ ∷ []) (sendSnapshotRequestᶜ ∷ [])
  else snapshotCompletedᶜ (recordSignatureᶜ ∷ confirmSnapshotᶜ ∷ []) []

-- An already-applied ID is a no-op before receipt, validation or timeout. This
-- protects the validated payload against both witness replacement and deletion.
reqTxKnownOutcomeRef : Bool → Bool → Nat → Bool → Nat → Nat → Nat → ReqTxOutcomeᶜ
reqTxKnownOutcomeRef true _ _ _ _ _ _ = reqTxOutcomeᶜ reqTxFinishedᶜ [] []
reqTxKnownOutcomeRef false applicable ttl inFlight m sn party = reqTxOutcomeRef applicable ttl inFlight m sn party

{-# COMPILE GHC reqSnOutcomeRef as hsReqSnOutcomeRef #-}
{-# COMPILE GHC ackSnOutcomeRef as hsAckSnOutcomeRef #-}
{-# COMPILE GHC reqTxKnownOutcomeRef as hsReqTxKnownOutcomeRef #-}

-- Retained-event phase projections. These are replay
-- semantics, not admission rules. Checkpoints replace the complete machine;
-- foreign-head filtering occurs before these functions. Payloads, signature
-- maps, versions and slot history are outside this abstraction. The Booleans
-- below are explicit abstraction inputs, not proofs.
-- DepositRecorded and DepositExpired change the tracked-deposit projection,
-- not the coordination phase. CommitApproved and DecommitApproved report a
-- preceding snapshot confirmation; DecommitInvalid reports rejection or an
-- already released reservation. They project to otherEventᶜ.
-- Activation and recovery can change the selected deposit independently of
-- its tracked status. Only fresh settlement makes deposited outputs spendable;
-- payload reconstruction and repeated-settlement idempotence are Haskell checks.
-- Diagram edge labels are presentation metadata, outside this projection.
-- One Head has a terminal lifecycle. Readiness and pending local fanout
-- requests are independent data within Closed, not protocol phases. A node
-- starts a separate Idle machine when it accepts initialization of another Head.
data LifecyclePhaseᶜ : Set where
  idleHeadᶜ openHeadᶜ closedHeadᶜ fanoutProgressᶜ finalizedHeadᶜ : LifecyclePhaseᶜ
{-# FOREIGN GHC data HsLifecyclePhase = IdleHead | OpenHead | ClosedHead | FanoutProgress | FinalizedHead deriving (Eq, Show, Enum, Bounded) #-}
{-# COMPILE GHC LifecyclePhaseᶜ = data HsLifecyclePhase (IdleHead | OpenHead | ClosedHead | FanoutProgress | FinalizedHead) #-}

data LifecycleEventᶜ : Set where
  openedᶜ closedᶜ contestedᶜ readyᶜ fanoutStartedᶜ partialObservedᶜ fanoutRevertedᶜ fannedOutᶜ unchangedᶜ : LifecycleEventᶜ
{-# FOREIGN GHC data HsLifecycleEvent = Opened | Closed | Contested | Ready | FanoutStarted | PartialObserved | FanoutReverted | FannedOut | Unchanged deriving (Eq, Show, Enum, Bounded) #-}
{-# COMPILE GHC LifecycleEventᶜ = data HsLifecycleEvent (Opened | Closed | Contested | Ready | FanoutStarted | PartialObserved | FanoutReverted | FannedOut | Unchanged) #-}

-- An observed partial fanout advances the phase even when none of its outputs
-- match the local snapshot. Output matching is separate bookkeeping.
-- Haskell fanout conversion preserves the supplied chain state: local requests
-- reuse it, while observations update it before conversion. Chain state is
-- outside this phase projection.
lifecyclePhaseRef : LifecyclePhaseᶜ → LifecycleEventᶜ → LifecyclePhaseᶜ
lifecyclePhaseRef idleHeadᶜ openedᶜ = openHeadᶜ
lifecyclePhaseRef openHeadᶜ closedᶜ = closedHeadᶜ
lifecyclePhaseRef closedHeadᶜ contestedᶜ = closedHeadᶜ
lifecyclePhaseRef closedHeadᶜ partialObservedᶜ = fanoutProgressᶜ
lifecyclePhaseRef closedHeadᶜ fannedOutᶜ = finalizedHeadᶜ
lifecyclePhaseRef fanoutProgressᶜ fannedOutᶜ = finalizedHeadᶜ
lifecyclePhaseRef phase _ = phase

-- Coordination is absent outside Open. A request can replace an in-flight
-- snapshot in raw replay; protocol guards normally prevent that replacement.
-- headOpened denotes an opening accepted by the lifecycle projection above.
-- Without a collecting candidate, acknowledgements and confirmations without
-- an explicit snapshot leave the coordinated owner unchanged.
data CoordinationPhaseᶜ : Set where
  outsideHeadᶜ noRequestSeenᶜ snapshotIdleᶜ requestSentᶜ collectingᶜ : CoordinationPhaseᶜ
{-# FOREIGN GHC data HsCoordinationPhase = OutsideHead | NoRequestSeen | SnapshotIdle | RequestSent | Collecting deriving (Eq, Show, Enum, Bounded) #-}
{-# COMPILE GHC CoordinationPhaseᶜ = data HsCoordinationPhase (OutsideHead | NoRequestSeen | SnapshotIdle | RequestSent | Collecting) #-}

data CoordinationEventᶜ : Set where
  headOpenedᶜ headClosedᶜ requestDecidedᶜ snapshotRequestedᶜ snapshotConfirmedᶜ localClearedᶜ settlementObservedᶜ otherEventᶜ : CoordinationEventᶜ
{-# FOREIGN GHC data HsCoordinationEvent = HeadOpened | HeadClosed | RequestDecided | SnapshotRequested | SnapshotConfirmed | LocalCleared | SettlementObserved | OtherEvent deriving (Eq, Show, Enum, Bounded) #-}
{-# COMPILE GHC CoordinationEventᶜ = data HsCoordinationEvent (HeadOpened | HeadClosed | RequestDecided | SnapshotRequested | SnapshotConfirmed | LocalCleared | SettlementObserved | OtherEvent) #-}

coordinationPhaseRef : CoordinationPhaseᶜ → CoordinationEventᶜ → Bool → Bool → Bool → CoordinationPhaseᶜ
coordinationPhaseRef outsideHeadᶜ headOpenedᶜ _ _ _ = noRequestSeenᶜ
coordinationPhaseRef _ headClosedᶜ _ _ _ = outsideHeadᶜ
coordinationPhaseRef outsideHeadᶜ _ _ _ _ = outsideHeadᶜ
coordinationPhaseRef _ requestDecidedᶜ _ _ _ = requestSentᶜ
coordinationPhaseRef _ snapshotRequestedᶜ _ _ _ = collectingᶜ
coordinationPhaseRef collectingᶜ snapshotConfirmedᶜ _ _ _ = snapshotIdleᶜ
coordinationPhaseRef phase snapshotConfirmedᶜ _ explicit _ = if explicit then snapshotIdleᶜ else phase
coordinationPhaseRef _ localClearedᶜ initial _ _ = if initial then noRequestSeenᶜ else snapshotIdleᶜ
coordinationPhaseRef collectingᶜ settlementObservedᶜ _ _ _ = collectingᶜ
coordinationPhaseRef phase settlementObservedᶜ _ _ fresh = if fresh then snapshotIdleᶜ else phase
coordinationPhaseRef phase _ _ _ _ = phase

-- The tracked deposit has a status and a separate consuming observation. A
-- rollback restores the stored status; it does not recompute it from time.
-- These are projections of independent fields.
data TrackedPhaseᶜ : Set where
  missingDepositᶜ inactiveDepositᶜ activeDepositᶜ expiredDepositᶜ consumedDepositᶜ : TrackedPhaseᶜ
{-# FOREIGN GHC data HsTrackedPhase = MissingDeposit | InactiveDeposit | ActiveDeposit | ExpiredDeposit | ConsumedDeposit deriving (Eq, Show, Enum, Bounded) #-}
{-# COMPILE GHC TrackedPhaseᶜ = data HsTrackedPhase (MissingDeposit | InactiveDeposit | ActiveDeposit | ExpiredDeposit | ConsumedDeposit) #-}

statusPhase : DepositStatusᶜ → TrackedPhaseᶜ
statusPhase inactiveᶜ = inactiveDepositᶜ
statusPhase activeᶜ = activeDepositᶜ
statusPhase expiredᶜ = expiredDepositᶜ

-- action: 0 observe, 1 update, 2 consume, 3 rollback. status is the new
-- payload status for observe/update, otherwise the retained payload status.
trackedDepositPhaseRef : TrackedPhaseᶜ → Nat → DepositStatusᶜ → Bool → Bool → TrackedPhaseᶜ
trackedDepositPhaseRef _ 0 status _ _ = statusPhase status
trackedDepositPhaseRef missingDepositᶜ _ _ _ _ = missingDepositᶜ
trackedDepositPhaseRef consumedDepositᶜ 1 _ _ _ = consumedDepositᶜ
trackedDepositPhaseRef _ 1 status _ _ = statusPhase status
trackedDepositPhaseRef _ 2 _ _ _ = consumedDepositᶜ
trackedDepositPhaseRef _ 3 _ true _ = missingDepositᶜ
trackedDepositPhaseRef consumedDepositᶜ 3 status false true = statusPhase status
trackedDepositPhaseRef phase _ _ _ _ = phase

-- Pending action projection: outside=0, none=1, deposit=2, decommit=3, both=4.
-- The last case is representable in persisted data; admission prevents it.
pendingIncrementPhaseRef : Bool → Bool → Bool → Nat
pendingIncrementPhaseRef false _ _ = 0
pendingIncrementPhaseRef true false false = 1
pendingIncrementPhaseRef true true false = 2
pendingIncrementPhaseRef true false true = 3
pendingIncrementPhaseRef true true true = 4

{-# COMPILE GHC lifecyclePhaseRef as hsLifecyclePhaseRef #-}
{-# COMPILE GHC coordinationPhaseRef as hsCoordinationPhaseRef #-}
{-# COMPILE GHC trackedDepositPhaseRef as hsTrackedDepositPhaseRef #-}
{-# COMPILE GHC pendingIncrementPhaseRef as hsPendingIncrementPhaseRef #-}

-- ReqTx, ReqSn and AckSn comparisons run against the production crem phase
-- machines with program actions. This reference is independent of that
-- control-flow encoding. Phase typing adds no coverage
-- of primitive correctness, payloads or Haskell evaluation to this projection.

-- ReqDec terminal and event/effect projection. The selected-commit flag is
-- supplied after deposit selection. Accepted decommits have confirmed inputs.
-- This excludes deferred work, ledger payloads and requested snapshot contents.
-- Each result names the whole ordered outcome: invalidation has one change and
-- no effects; acceptance records one decommit and optionally sends one ReqSn.
-- In particular ReqDec does not record SnapshotRequestDecided.
-- The existing-decommit flag describes coordinated state, distinct from the
-- incoming transaction carried by DecommitInvalid; that payload is not projected.
data ReqDecOutcomeᶜ : Set where
  decWaitCommitᶜ decInvalidCommitᶜ decWaitExistingᶜ decInvalidExistingᶜ
    decWaitLedgerᶜ decInvalidLedgerᶜ decEmptyOutputsᶜ decRecordedᶜ decRequestedᶜ : ReqDecOutcomeᶜ
{-# FOREIGN GHC data HsReqDecOutcome = ReqDecWaitCommit | ReqDecInvalidCommit
                   | ReqDecWaitExisting | ReqDecInvalidExisting | ReqDecWaitLedger
                   | ReqDecInvalidLedger | ReqDecEmptyOutputs | ReqDecRecorded
                   | ReqDecRequested deriving (Eq, Show) #-}
{-# COMPILE GHC ReqDecOutcomeᶜ = data HsReqDecOutcome
    (ReqDecWaitCommit | ReqDecInvalidCommit | ReqDecWaitExisting | ReqDecInvalidExisting
    | ReqDecWaitLedger | ReqDecInvalidLedger | ReqDecEmptyOutputs | ReqDecRecorded | ReqDecRequested) #-}

-- Selected commit, existing decommit, applicability, nonempty outputs, TTL,
-- snapshot in flight, party count minus one, next number and local party index.
reqDecOutcomeRef : Bool → Bool → Bool → Bool → Nat → Bool → Nat → Nat → Nat → ReqDecOutcomeᶜ
reqDecOutcomeRef true _ _ _ zero _ _ _ _ = decInvalidCommitᶜ
reqDecOutcomeRef true _ _ _ (suc _) _ _ _ _ = decWaitCommitᶜ
reqDecOutcomeRef false true _ _ zero _ _ _ _ = decInvalidExistingᶜ
reqDecOutcomeRef false true _ _ (suc _) _ _ _ _ = decWaitExistingᶜ
reqDecOutcomeRef false false false _ zero _ _ _ _ = decInvalidLedgerᶜ
reqDecOutcomeRef false false false _ (suc _) _ _ _ _ = decWaitLedgerᶜ
reqDecOutcomeRef false false true false _ _ _ _ _ = decEmptyOutputsᶜ
reqDecOutcomeRef false false true true _ inFlight m sn party =
  if not inFlight && leaderRef m sn party then decRequestedᶜ else decRecordedᶜ

-- Recover checks registration, finalized-increment ownership, then whether
-- chain time is strictly past the deposit deadline. Deposit status is irrelevant.
data RecoverOutcomeᶜ : Set where
  recoveryMissingᶜ recoveryBlockedᶜ recoveryTooEarlyᶜ recoveryPostedᶜ : RecoverOutcomeᶜ
{-# FOREIGN GHC data HsRecoverOutcome = RecoveryMissing | RecoveryBlocked | RecoveryTooEarly | RecoveryPosted deriving (Eq, Show) #-}
{-# COMPILE GHC RecoverOutcomeᶜ = data HsRecoverOutcome (RecoveryMissing | RecoveryBlocked | RecoveryTooEarly | RecoveryPosted) #-}
recoverOutcomeRef : Bool → Bool → Bool → RecoverOutcomeᶜ
recoverOutcomeRef false _ _ = recoveryMissingᶜ
recoverOutcomeRef true true _ = recoveryBlockedᶜ
recoverOutcomeRef true false false = recoveryTooEarlyᶜ
recoverOutcomeRef true false true = recoveryPostedᶜ

{-# COMPILE GHC reqDecOutcomeRef as hsReqDecOutcomeRef #-}
{-# COMPILE GHC recoverOutcomeRef as hsRecoverOutcomeRef #-}

-- Complete-input migration: bounded decisions outside the snapshot round.
-- These projections check admission ordering and scalar guards, not the full
-- routing table, fanout multiset arithmetic, ledger/crypto, or chain validity.
-- Input kind: client=0, network=1, chain=2. Result: dispatch=0, unsafe=1,
-- unsynced client=2, wait for sync=3. Only client inputs have a size guard.
inputAdmissionRef : Nat → Bool → Bool → Nat
inputAdmissionRef 0 false _ = 1
inputAdmissionRef 0 true false = 2
inputAdmissionRef 1 _ false = 3
inputAdmissionRef _ _ _ = 0

-- Existing decommit, ledger applicability, nonempty outputs. Results follow
-- the client's priority: already pending=0, ledger invalid=1, empty=2, send=3.
clientDecommitRef : Bool → Bool → Bool → Nat
clientDecommitRef true _ _ = 0
clientDecommitRef false false _ = 1
clientDecommitRef false true false = 2
clientDecommitRef false true true = 3

-- An observed settlement can adopt a seen snapshot only at that number, with
-- its version exactly one behind the new version, matching incremental action,
-- and valid multisignature. Finalization itself does not depend on adoption.
adoptSettlementRef : Nat → Nat → Nat → Nat → Bool → Bool → Bool
adoptSettlementRef observed seen snapshotVersion newVersion actionMatches signaturesValid =
  (observed == seen) && ((suc snapshotVersion == newVersion) && (actionMatches && signaturesValid))

-- When no still-pending settlement can be reposted, retained finalized work is
-- reposted only for a rollback strictly before its observation slot.
repostFinalizedRef : Bool → Nat → Nat → Bool
repostFinalizedRef pending rolledBack observed = pending || (rolledBack < observed)

-- Remaining set empty; mode auto=0, selection=1, awaiting=2.
-- Action: wait=0, post remainder=1, post selection=2. Both partial-fanout
-- validators require a nonempty batch. An empty local remainder after an
-- intermediate observation signals an incomplete view; never post an empty final.
fanoutContinuationRef : Bool → Nat → Nat
fanoutContinuationRef true _ = 0
fanoutContinuationRef false 0 = 1
fanoutContinuationRef false 1 = 2
fanoutContinuationRef false _ = 0

{-# COMPILE GHC inputAdmissionRef as hsInputAdmissionRef #-}
{-# COMPILE GHC clientDecommitRef as hsClientDecommitRef #-}
{-# COMPILE GHC adoptSettlementRef as hsAdoptSettlementRef #-}
{-# COMPILE GHC repostFinalizedRef as hsRepostFinalizedRef #-}
{-# COMPILE GHC fanoutContinuationRef as hsFanoutContinuationRef #-}

-- Independent invariants for the coordinated state owners. These are
-- requirements, not a translation of the current event reducer: the historical
-- decommit schedule violates both. Outputs are natural-number identities, as
-- in SimpleTx. There is no Cardano validation, reference input, script, slot or
-- settlement model here; 'carried' means the same decommit is already signed.
reservationHeldRef : List Nat → List Nat → Bool
reservationHeldRef [] available = true
reservationHeldRef (input ∷ rest) available =
  not (elemᵇ input available) && reservationHeldRef rest available

decommitReadyRef : Bool → List Nat → List Nat → Bool
decommitReadyRef true inputs confirmed = true
decommitReadyRef false [] confirmed = true
decommitReadyRef false (input ∷ rest) confirmed =
  elemᵇ input confirmed && decommitReadyRef false rest confirmed

{-# COMPILE GHC reservationHeldRef as hsReservationHeldRef #-}
{-# COMPILE GHC decommitReadyRef as hsDecommitReadyRef #-}

-- Version and reservation projection of a decrement observation. Chain rollback
-- preserves both; a repeated observation must not release a newer reservation.
-- TransactionUpdate carries VersionAdvanced exactly when old < observed;
-- equal and older observations carry VersionNotAdvanced. The finalization
-- commands record chain observations, and this comparison controls version
-- advancement and reservation release independently of snapshot adoption.
-- The projections abstract the produced L1 output references retained by replay.
settlementVersionRef : Nat → Nat → Nat
settlementVersionRef old observed = if old < observed then observed else old

settlementReservationRef : Bool → Nat → Nat → Bool
settlementReservationRef pending old observed = pending && not (old < observed)

{-# COMPILE GHC settlementVersionRef as hsSettlementVersionRef #-}
{-# COMPILE GHC settlementReservationRef as hsSettlementReservationRef #-}

-- RebuildFromSnapshot reconstructs the optimistic ledger from an already-pruned
-- transaction sequence. This projection requires it to preserve the pending
-- reservation; ReplayPendingDecommit restores the recorded pending decommit.
reserveRebaseRef : List Nat → List Nat → List Nat
reserveRebaseRef reserved [] = []
reserveRebaseRef reserved (input ∷ rest) =
  if elemᵇ input reserved then reserveRebaseRef reserved rest
  else (input ∷ reserveRebaseRef reserved rest)

-- Newly available inputs warrant a decommit-only round. Carrying an already
-- signed decommit does not, on its own, warrant another round.
newDecommitReadyRef : Bool → List Nat → List Nat → Bool
newDecommitReadyRef carried inputs confirmed =
  not carried && decommitReadyRef false inputs confirmed

{-# COMPILE GHC reserveRebaseRef as hsReserveRebaseRef #-}
{-# COMPILE GHC newDecommitReadyRef as hsNewDecommitReadyRef #-}

-- Capacity policy for the deployed 32768-power setup. Counts are over output
-- references, after forming each union; overlapping entries count only once.
accumulatorCapacityRef : Nat
accumulatorCapacityRef = 32767

snapshotCapacityRef : Nat → Nat → Bool
snapshotCapacityRef withDecommit withCommit =
  (withDecommit < suc accumulatorCapacityRef) && (withCommit < suc accumulatorCapacityRef)

-- Admission counts include the decommit's outputs before they are excluded
-- from the spendable ledger. Pending local merges cannot provide confirmed space.
decommitCapacityRef : Nat → Nat → Nat → Bool
decommitCapacityRef outputCount localAfter confirmedAfter =
  (0 < outputCount) && snapshotCapacityRef localAfter confirmedAfter

-- A ledger-valid pending transaction can still be pruned for a held-output
-- collision or either fanout set exceeding the accumulator capacity.
pendingTxFitsRef : Bool → Bool → Nat → Nat → Bool
pendingTxFitsRef applicable outputsDisjoint withDecommit withCommit =
  applicable && outputsDisjoint && snapshotCapacityRef withDecommit withCommit

{-# COMPILE GHC accumulatorCapacityRef as hsAccumulatorCapacityRef #-}
{-# COMPILE GHC snapshotCapacityRef    as hsSnapshotCapacityRef    #-}
{-# COMPILE GHC decommitCapacityRef    as hsDecommitCapacityRef    #-}
{-# COMPILE GHC pendingTxFitsRef       as hsPendingTxFitsRef       #-}

-- The limit argument below models RuleEnvironment.snapshotLimits. Cardano
-- wiring supplies accumulatorCapacityRef; agreement tests also supply smaller
-- bounds directly, as well as padding to the deployed bound. The parameter does
-- not introduce a negotiated setting or change the deployed transition rules.
-- Small-set capacity model. Inputs are natural-number references; union removes
-- duplicate names. Prefix selection below covers ordinary transactions and a
-- carried commit. New deposits use the selected final ledger, and decommits are
-- covered by the separate admission predicates above. No script or slot model.
capacityUnique : List Nat → List Nat
capacityUnique [] = []
capacityUnique (x ∷ xs) = if elemᵇ x xs then capacityUnique xs else (x ∷ capacityUnique xs)

capacityUnion : List Nat → List Nat → List Nat
capacityUnion [] ys = capacityUnique ys
capacityUnion (x ∷ xs) ys = capacityUnion xs (if elemᵇ x ys then ys else (x ∷ ys))

capacityLength : List Nat → Nat
capacityLength [] = 0
capacityLength (_ ∷ xs) = suc (capacityLength xs)

capacityFitsRef : Nat → List Nat → List Nat → List Nat → Bool
capacityFitsRef limit active commit decommit =
  (capacityLength (capacityUnion active decommit) < suc limit) &&
  (capacityLength (capacityUnion active commit) < suc limit)

capacityApply : List Nat → List Nat → List Nat → List Nat
capacityApply available inputs outputs = capacityUnion (reserveRebaseRef inputs available) outputs

-- The returned count identifies the requested prefix. The held names belong to
-- the original base and carried commit, not just the running spendable ledger.
capacityPrefixRef : Nat → List Nat → List Nat → List (List Nat) → List (List Nat) → Nat
capacityPrefixRef limit base commit = go base
 where
  go : List Nat → List (List Nat) → List (List Nat) → Nat
  go available (inputs ∷ ins) (outputs ∷ outs) =
    if reservationHeldRef outputs (capacityUnion base commit) &&
       capacityFitsRef limit (capacityApply available inputs outputs) commit []
    then suc (go (capacityApply available inputs outputs) ins outs) else 0
  go _ _ _ = 0

-- Pruning can skip a blocked transaction and retain an independent later one.
-- Return the one-based positions kept, so tests compare identities, not counts.
capacityPruneRef : Nat → List Nat → List Nat → List Nat → List (List Nat) → List (List Nat) → List Nat
capacityPruneRef limit base commit decommit = go 1 base
 where
  go : Nat → List Nat → List (List Nat) → List (List Nat) → List Nat
  go index available (inputs ∷ ins) (outputs ∷ outs) =
    if decommitReadyRef false inputs available &&
       reservationHeldRef outputs (capacityUnion available commit) &&
       capacityFitsRef limit (capacityApply available inputs outputs) commit decommit
    then (index ∷ go (suc index) (capacityApply available inputs outputs) ins outs)
    else go (suc index) available ins outs
  go _ _ _ _ = []

{-# COMPILE GHC capacityFitsRef as hsCapacityFitsRef #-}
{-# COMPILE GHC capacityPrefixRef as hsCapacityPrefixRef #-}
{-# COMPILE GHC capacityPruneRef as hsCapacityPruneRef #-}

-- A locally recorded decommit is intent; a current-version certificate is
-- authority to decrement. Adoption can supply it without a recorded decommit.
-- These are protocol stages, not the presence/absence of a stored transaction.
data DecommitPhaseᶜ : Set where
  noDecommitᶜ pendingDecommitᶜ awaitingDecommitSettlementᶜ : DecommitPhaseᶜ

-- Legal non-identity transitions. AwaitingDecommitSettlement -> Pending is absent:
-- a different local decommit cannot replace an unsettled certificate.
-- RecordPending records a checked decommit. The Haskell owner refuses this
-- command in either occupied phase, keeping its state and emitting no events.
-- Replay imports recorded facts.
data DecommitTransitionᶜ : DecommitPhaseᶜ → DecommitPhaseᶜ → Set where
  unchangedᵈ : ∀ {phase} → DecommitTransitionᶜ phase phase
  recordPendingᵈ : DecommitTransitionᶜ noDecommitᶜ pendingDecommitᶜ
  invalidateᵈ : DecommitTransitionᶜ pendingDecommitᶜ noDecommitᶜ
  confirmᵈ : DecommitTransitionᶜ pendingDecommitᶜ awaitingDecommitSettlementᶜ
  adoptᵈ : DecommitTransitionᶜ noDecommitᶜ awaitingDecommitSettlementᶜ
  settleᵈ : DecommitTransitionᶜ awaitingDecommitSettlementᶜ noDecommitᶜ

-- An empty type expresses the forbidden transition independently of Haskell.
data ImpossibleDecommitTransition : Set where

cannotReplaceAuthorisedDecommit :
  DecommitTransitionᶜ awaitingDecommitSettlementᶜ pendingDecommitᶜ → ImpossibleDecommitTransition
cannotReplaceAuthorisedDecommit ()

-- Natural-number output identities; `available` includes the retained ordinary
-- dependency chain, before removing the reservation. Missing confirmed inputs
-- alone do not establish a conflict. Scripts and time validity are excluded.
retainReservationRef : Bool → Bool → List Nat → List Nat → Bool
retainReservationRef carried otherAuthorised inputs available =
  carried || (not otherAuthorised && decommitReadyRef false inputs available)

-- The same predicate controls admission with or without a locally stored tx.
decommitAdmissionRef : Bool → Bool → Bool
decommitAdmissionRef pending authorised = not (pending || authorised)

-- Verification context uses ordered party identities, not sets. These are
-- abstract identities; cryptographic verification remains an external premise.
-- Hydra.Tx.Crypto.MultiSignature owns count/order checks for both runtimes;
-- Hydra.Tx.Crypto.Signature supplies individual verification.
-- Snapshot fields and accumulator updates are shared; Encoding and Commitment
-- supply the runtime primitives.
-- Both builds compile the shared protocol and interface modules directly.
sameParties : List Nat → List Nat → Bool
sameParties [] [] = true
sameParties (x ∷ xs) (y ∷ ys) = (x == y) && sameParties xs ys
sameParties _ _ = false

verificationContextRef : Nat → Nat → List Nat → List Nat → Bool
verificationContextRef head verifiedHead parties verifiedParties =
  (head == verifiedHead) && sameParties parties verifiedParties

{-# COMPILE GHC retainReservationRef as hsRetainReservationRef #-}
{-# COMPILE GHC decommitAdmissionRef as hsDecommitAdmissionRef #-}
{-# COMPILE GHC verificationContextRef as hsVerificationContextRef #-}

-- Candidate payloads outlive local ReqDec ordering. Outputs are finite sets of
-- natural-number references. Result 0 selects the local reservation; suc n
-- selects registry entry n. Empty outputs do not identify a decommit. Ledger
-- validity, witnesses, persistence bytes and registry key integrity are excluded.
sameDecommitOutputs : List Nat → List Nat → Bool
sameDecommitOutputs [] _ = false
sameDecommitOutputs expected actual =
  decommitReadyRef false expected actual && decommitReadyRef false actual expected

findDecommitPayload : Nat → List Nat → List (List Nat) → Maybe Nat
findDecommitPayload index outputs [] = nothing
findDecommitPayload index outputs (candidate ∷ rest) =
  if sameDecommitOutputs outputs candidate then just index
  else findDecommitPayload (suc index) outputs rest

carriedDecommitPayloadRef : Bool → List Nat → List Nat → List (List Nat) → Maybe Nat
carriedDecommitPayloadRef false _ _ _ = nothing
carriedDecommitPayloadRef true outputs reserved registry =
  if sameDecommitOutputs outputs reserved then just zero
  else findDecommitPayload 1 outputs registry

-- Request selection must satisfy the same carry obligation as the receiver.
carriedDecommitRequestRef : Bool → Bool → Bool → Bool
carriedDecommitRequestRef sameVersion authorised matchingPayload =
  not (sameVersion && authorised) || matchingPayload

reqSn-before-reqDec-retains-payload :
  carriedDecommitPayloadRef true (10 ∷ []) [] ((10 ∷ []) ∷ []) ≡ just 1
reqSn-before-reqDec-retains-payload = refl

settlement-does-not-revive-payload : ∀ outputs reserved registry →
  carriedDecommitPayloadRef false outputs reserved registry ≡ nothing
settlement-does-not-revive-payload _ _ _ = refl

missing-carried-payload-blocks-request :
  carriedDecommitRequestRef true true false ≡ false
missing-carried-payload-blocks-request = refl

{-# COMPILE GHC carriedDecommitPayloadRef as hsCarriedDecommitPayloadRef #-}
{-# COMPILE GHC carriedDecommitRequestRef as hsCarriedDecommitRequestRef #-}

-- These are concrete bounded equations for observable terminal outcomes,
-- not a proof about the Haskell interpreter or primitive effects.
reqTx-wait-retains-receipt :
  reqTxOutcomeRef false 1 false 2 1 0 ≡
    reqTxOutcomeᶜ reqTxWaitingᶜ (reqTxReceivedᶜ ∷ []) []
reqTx-wait-retains-receipt = refl

invalid-final-ack-discards-staged-signature :
  ackSnOutcomeRef collectingSignaturesᶜ 1 1 (0 ∷ 1 ∷ []) 2 2 false true 0 ≡
    snapshotRejectedᶜ invalidSignatureSetᶜ
invalid-final-ack-discards-staged-signature = refl

client-decommit-checks-ledger-before-empty-outputs :
  clientDecommitRef false false false ≡ 1
client-decommit-checks-ledger-before-empty-outputs = refl

reqDec-ledger-failure-waits-with-budget :
  reqDecOutcomeRef false false false false 1 false 3 1 1 ≡ decWaitLedgerᶜ
reqDec-ledger-failure-waits-with-budget = refl

settlement-invalid-signatures-prevent-adoption :
  adoptSettlementRef 1 1 0 1 true false ≡ false
settlement-invalid-signatures-prevent-adoption = refl

-- Version advancement is independent of the adoption predicate above.
settlement-still-advances-version : settlementVersionRef 0 1 ≡ 1
settlement-still-advances-version = refl

-- Live snapshot ownership is distinct from importing retained events. A
-- collecting owner cannot start another request; recovery has no live edge.
data SnapshotOwnerPhaseᶜ : Set where
  availableOwnerᶜ requestedOwnerᶜ collectingOwnerᶜ : SnapshotOwnerPhaseᶜ

data SnapshotOwnerTransitionᶜ : SnapshotOwnerPhaseᶜ → SnapshotOwnerPhaseᶜ → Set where
  unchangedˢ : ∀ {phase} → SnapshotOwnerTransitionᶜ phase phase
  requestˢ : SnapshotOwnerTransitionᶜ availableOwnerᶜ requestedOwnerᶜ
  receiveˢ : SnapshotOwnerTransitionᶜ availableOwnerᶜ collectingOwnerᶜ
  acceptˢ : SnapshotOwnerTransitionᶜ requestedOwnerᶜ collectingOwnerᶜ
  resetRequestˢ : SnapshotOwnerTransitionᶜ requestedOwnerᶜ availableOwnerᶜ
  finishCandidateˢ : SnapshotOwnerTransitionᶜ collectingOwnerᶜ availableOwnerᶜ

data ImpossibleSnapshotTransition : Set where

cannotRestartCollecting :
  SnapshotOwnerTransitionᶜ collectingOwnerᶜ requestedOwnerᶜ → ImpossibleSnapshotTransition
cannotRestartCollecting ()

-- Numeric bridge for the three phases above: available=0, requested=1,
-- collecting=2. Other numbers are outside the projection.
liveSnapshotEdgeRef : Nat → Nat → Bool
liveSnapshotEdgeRef 0 0 = true
liveSnapshotEdgeRef 0 1 = true
liveSnapshotEdgeRef 0 2 = true
liveSnapshotEdgeRef 1 0 = true
liveSnapshotEdgeRef 1 1 = true
liveSnapshotEdgeRef 1 2 = true
liveSnapshotEdgeRef 2 0 = true
liveSnapshotEdgeRef 2 2 = true
liveSnapshotEdgeRef _ _ = false

-- Identities contain exactly Head, version, number and signing-content token.
-- The token abstracts canonical bytes. Haskell's opaque CachedSnapshot binds
-- its snapshot to a trusted lazy cache through a smart constructor and read-only
-- accessors. State and live owners share this value across restoration and
-- acknowledgements; decoding derives it again from the snapshot without
-- changing the serialized format. Canonical cache contents and
-- valid signatures are premises, not properties proved by this projection.
candidateIdentityRef : List Nat → List Nat → Bool
candidateIdentityRef (h ∷ v ∷ n ∷ b ∷ []) (h′ ∷ v′ ∷ n′ ∷ b′ ∷ []) =
  (h == h′) && (v == v′) && (n == n′) && (b == b′)
candidateIdentityRef _ _ = false

candidateConfirmationRef : Bool → List Nat → List Nat → List Nat → List Nat → Bool
candidateConfirmationRef collecting current supplied parties verifiedParties =
  collecting && candidateIdentityRef current supplied && sameParties parties verifiedParties

no-owner-no-confirmation : ∀ current supplied parties verifiedParties →
  candidateConfirmationRef false current supplied parties verifiedParties ≡ false
no-owner-no-confirmation _ _ _ _ = refl

another-round-is-not-this-candidate :
  candidateConfirmationRef true (0 ∷ 0 ∷ 1 ∷ 0 ∷ []) (0 ∷ 0 ∷ 2 ∷ 0 ∷ [])
    (1 ∷ 2 ∷ 3 ∷ []) (1 ∷ 2 ∷ 3 ∷ []) ≡ false
another-round-is-not-this-candidate = refl

-- The working settlement version is deliberately absent: settlement alone
-- does not replace the candidate whose final acknowledgement can arrive later.
same-owned-candidate-confirms :
  candidateConfirmationRef true (0 ∷ 0 ∷ 1 ∷ 0 ∷ []) (0 ∷ 0 ∷ 1 ∷ 0 ∷ [])
    (1 ∷ 2 ∷ 3 ∷ []) (1 ∷ 2 ∷ 3 ∷ []) ≡ true
same-owned-candidate-confirms = refl

{-# COMPILE GHC liveSnapshotEdgeRef as hsLiveSnapshotEdgeRef #-}
{-# COMPILE GHC candidateConfirmationRef as hsCandidateConfirmationRef #-}

-- Haskell shares the owned identity and cached bytes through restoration,
-- event aggregation, signature collection and settlement,
-- retiring it on confirmation. Heap sharing and encoding counts are outside this
-- value-level projection; the same identity and phase predicates still apply.

-- Selection and signed authority are independent of deposit registry status.
-- The signed claim remains visible until a new version or certificate retires
-- it, even if recovery or the rollback margin already permits dropping it.
data CommitPhaseᶜ : Set where
  noCommitᶜ selectedCommitᶜ awaitingCommitSettlementᶜ : CommitPhaseᶜ
{-# FOREIGN GHC data HsCommitPhase = NoCommit | CommitSelected | AwaitingCommitSettlement deriving (Eq, Show) #-}
{-# COMPILE GHC CommitPhaseᶜ = data HsCommitPhase (NoCommit | CommitSelected | AwaitingCommitSettlement) #-}

-- Registry eligibility and signed approval remain separate from selection.
commitPhaseRef : Bool → Nat → Nat → Bool → CommitPhaseᶜ
commitPhaseRef selected version signedVersion claimsCommit =
  if (version == signedVersion) && claimsCommit then awaitingCommitSettlementᶜ
  else if selected then selectedCommitᶜ else noCommitᶜ

adoption-without-selection-awaits : commitPhaseRef false 0 0 true ≡ awaitingCommitSettlementᶜ
adoption-without-selection-awaits = refl

settlement-before-confirmation-retires : commitPhaseRef false 1 0 true ≡ noCommitᶜ
settlement-before-confirmation-retires = refl

retirement-preserves-selection : commitPhaseRef true 1 0 true ≡ selectedCommitᶜ
retirement-preserves-selection = refl

{-# COMPILE GHC commitPhaseRef as hsCommitPhaseRef #-}

-- Eligibility changes do not undo consumption. A rollback before consumption
-- restores the stored eligibility, including expiry, while keeping the record.
consumed-expiry-stays-consumed :
  trackedDepositPhaseRef consumedDepositᶜ 1 expiredᶜ false false ≡ consumedDepositᶜ
consumed-expiry-stays-consumed = refl

rollback-restores-expired :
  trackedDepositPhaseRef consumedDepositᶜ 3 expiredᶜ false true ≡ expiredDepositᶜ
rollback-restores-expired = refl

contest-preserves-closed : lifecyclePhaseRef closedHeadᶜ contestedᶜ ≡ closedHeadᶜ
contest-preserves-closed = refl

closed-does-not-reopen : lifecyclePhaseRef closedHeadᶜ openedᶜ ≡ closedHeadᶜ
closed-does-not-reopen = refl

partial-does-not-reopen : lifecyclePhaseRef fanoutProgressᶜ openedᶜ ≡ fanoutProgressᶜ
partial-does-not-reopen = refl

pending-remains-closed : lifecyclePhaseRef closedHeadᶜ fanoutStartedᶜ ≡ closedHeadᶜ
pending-remains-closed = refl

cancellation-preserves-closed : lifecyclePhaseRef closedHeadᶜ fanoutRevertedᶜ ≡ closedHeadᶜ
cancellation-preserves-closed = refl

partial-cannot-cancel : lifecyclePhaseRef fanoutProgressᶜ fanoutRevertedᶜ ≡ fanoutProgressᶜ
partial-cannot-cancel = refl

observer-enters-partial : lifecyclePhaseRef closedHeadᶜ partialObservedᶜ ≡ fanoutProgressᶜ
observer-enters-partial = refl

full-fanout-finalizes : lifecyclePhaseRef closedHeadᶜ fannedOutᶜ ≡ finalizedHeadᶜ
full-fanout-finalizes = refl

partial-fanout-finalizes : lifecyclePhaseRef fanoutProgressᶜ fannedOutᶜ ≡ finalizedHeadᶜ
partial-fanout-finalizes = refl

finalized-is-terminal : ∀ event → lifecyclePhaseRef finalizedHeadᶜ event ≡ finalizedHeadᶜ
finalized-is-terminal event = refl

-- Shared Haskell admission returns opaque checked inputs. The caller still owns
-- retry/report policy; the independent equations above remain unchanged. These
-- boundary equations also exclude retrying intrinsically empty-output requests.
reqDec-empty-outputs-do-not-wait :
  reqDecOutcomeRef false false true false 1 false 3 1 1 ≡ decEmptyOutputsᶜ
reqDec-empty-outputs-do-not-wait = refl

reqDec-expired-ledger-failure-is-invalid :
  reqDecOutcomeRef false false false true 0 false 3 1 1 ≡ decInvalidLedgerᶜ
reqDec-expired-ledger-failure-is-invalid = refl

-- Tick emits activation and expiry, but no deactivation event. When time moves
-- backwards into the inactive interval, request selection uses the retained
-- status, exactly as event replay does.
effectiveDepositStatusRef : DepositStatusᶜ → DepositStatusᶜ → DepositStatusᶜ
effectiveDepositStatusRef retained inactiveᶜ = retained
effectiveDepositStatusRef _ activeᶜ = activeᶜ
effectiveDepositStatusRef _ expiredᶜ = expiredᶜ
{-# COMPILE GHC effectiveDepositStatusRef as hsEffectiveDepositStatusRef #-}

tick-does-not-erase-retained-activation :
  effectiveDepositStatusRef activeᶜ inactiveᶜ ≡ activeᶜ
tick-does-not-erase-retained-activation = refl

tick-does-not-erase-retained-expiry :
  effectiveDepositStatusRef expiredᶜ inactiveᶜ ≡ expiredᶜ
tick-does-not-erase-retained-expiry = refl

-- One persisted assignment per accepted partial acknowledgement.
partial-ack-records-once :
  ackSnOutcomeRef collectingSignaturesᶜ 1 1 [] 0 2 true false 0 ≡
    snapshotCompletedᶜ (recordSignatureᶜ ∷ []) []
partial-ack-records-once = refl

-- Releasing a reservation restores the ledger rebuilt from the owned candidate,
-- or the confirmed snapshot if none is owned, followed by retained ordinary
-- transactions. The projection takes that rebuilt ledger as a premise; it does
-- not validate the snapshot or transactions. Old observations keep the local view.
settlementUTxORef : Bool → Nat → Nat → List Nat → List Nat → List Nat
settlementUTxORef pending old observed current rebuilt =
  if pending && (old < observed) then rebuilt else current

-- The candidate spends input 1; a different reservation holds input 2, and an
-- ordinary transaction spends input 3 to create 30. Release restores only 2.
settlement-releases-unspent-reservation :
  settlementUTxORef true 0 1 (30 ∷ []) (2 ∷ 30 ∷ []) ≡ (2 ∷ 30 ∷ [])
settlement-releases-unspent-reservation = refl

settlement-without-reservation-preserves-ledger : ∀ old observed current rebuilt →
  settlementUTxORef false old observed current rebuilt ≡ current
settlement-without-reservation-preserves-ledger _ _ _ _ = refl

repeated-settlement-preserves-new-reservation : ∀ current rebuilt →
  settlementUTxORef true 1 1 current rebuilt ≡ current
repeated-settlement-preserves-new-reservation _ _ = refl

{-# COMPILE GHC settlementUTxORef as hsSettlementUTxORef #-}

-- The Haskell workflow driver executes the same typed transitions directly;
-- intermediate machine wrappers are outside this reference. Differential tests
-- compare its complete instruction trace and outcome with the generic Crem
-- runner, including suspension and rejection.
-- The API retains state owners across events. MachineSpec checks every prefix
-- against reconstruction and CBOR recovery, including the phase projections
-- above. Retention changes neither event order nor checkpoint restoration.

-- A clock observation supplies its slot and corresponding time together.
-- Slot-to-time conversion is a chain-backend premise. Protocol-state events
-- alone do not advance this clock, including HeadOpened and ChainRolledBack.
data ChainClockᶜ : Set where
  chainClockᶜ : Nat → Nat → ChainClockᶜ
{-# FOREIGN GHC data HsChainClock = ChainClock Integer Integer deriving (Eq, Show) #-}
{-# COMPILE GHC ChainClockᶜ = data HsChainClock (ChainClock) #-}

chainClockRef : ChainClockᶜ → Maybe ChainClockᶜ → ChainClockᶜ
chainClockRef previous nothing = previous
chainClockRef _ (just observed) = observed

clock-observation-replaces-both : ∀ previous slot time →
  chainClockRef previous (just (chainClockᶜ slot time)) ≡ chainClockᶜ slot time
clock-observation-replaces-both _ _ _ = refl

protocol-event-preserves-clock : ∀ previous →
  chainClockRef previous nothing ≡ previous
protocol-event-preserves-clock _ = refl

{-# COMPILE GHC chainClockRef as hsChainClockRef #-}

-- Deposit rejection is a client notification, not a change to deposit eligibility.
-- For one tracked deposit, notify when there is no previous report or when the
-- snapshot number or policy reason changes. Reason equality is supplied by the caller.
depositPolicyNoticeRef : Maybe Nat → Nat → Bool → Bool
depositPolicyNoticeRef nothing _ _ = true
depositPolicyNoticeRef (just previous) current sameReason = not ((previous == current) && sameReason)

first-deposit-rejection-is-visible : ∀ current sameReason →
  depositPolicyNoticeRef nothing current sameReason ≡ true
first-deposit-rejection-is-visible _ _ = refl

{-# COMPILE GHC depositPolicyNoticeRef as hsDepositPolicyNoticeRef #-}

-- A node can submit Init only when it is synced, is Idle or Finalized,
-- and all participants have confirmed matching policy settings, including
-- the absence of a policy. A timeout leaves agreement false.
-- An Init already on the chain is still processed.
initPolicyReadyRef : Bool → Bool → Bool → Bool
initPolicyReadyRef synced initializable agreed = synced && initializable && agreed

init-without-agreement-waits : ∀ synced initializable →
  initPolicyReadyRef synced initializable false ≡ false
init-without-agreement-waits false _ = refl
init-without-agreement-waits true false = refl
init-without-agreement-waits true true = refl

init-with-agreement-and-readiness-proceeds : initPolicyReadyRef true true true ≡ true
init-with-agreement-and-readiness-proceeds = refl

{-# COMPILE GHC initPolicyReadyRef as hsInitPolicyReadyRef #-}
