-- Executable, decidable reference checker for the on-chain validator conditions.
--
-- This module is the EXTRACTABLE half of the Agda↔Haskell correspondence (Tier 2): it is
-- self-contained over concrete `Agda.Builtin` types (Nat→Integer, Bool→Bool, List→[]) and
-- carries `FOREIGN`/`COMPILE GHC` bindings so MAlonzo extracts it to clean Haskell, which the
-- `hydra-tx` differential test runs as a second oracle alongside the real Plutus validator.
--
-- It mirrors only the DECIDABLE conjuncts of the validity bundles in `OnChain.lagda.typ`
-- (state-machine shape, version discipline, deadline/bounds arithmetic, snapshot ordering,
-- contester checks). The crypto/value/accumulator conjuncts are lumped into an injected `Ops`
-- record, supplied (mocked) from Haskell. Correspondence to the abstract `closeValid` is proved
-- (separately, typecheck-only) in `ReferenceBridge.lagda.typ`.
--
-- Fee funding and collateral are outside these script checkers. The node wallet selects
-- ada-only fee/collateral inputs and Init seeds, without a collateral return; full Cardano
-- ledger tests cover this selection and whole-transaction value conservation separately.
--
-- NB on imports: this module stays SELF-CONTAINED over `Agda.Builtin.{Bool,Nat,List}`. Two reasons:
-- (1) Prelude/OnChain/abstract-set-theory do not extract at all; (2) even stdlib modules that DO
-- extract balloon the committed `generated/MAlonzo` tree - importing `Data.Bool.Base` just for `not`
-- pulls in `Level`/`Data.Empty`/`Data.Irrelevant`/`Data.Unit.Base` and grows the tree from 7 to 13
-- generated files (measured). So the few small Bool/Nat helpers below are hand-rolled on purpose; the
-- structural `_==ᵇ_`/`_≤ᵇ_`/`_<ᵇ_` additionally let their reflection lemmas be PROVED (not postulated)
-- in `RefReflection`. The PROOF-side modules (RefReflection, ReferenceBridge) are typecheck-only and
-- import stdlib freely - minimality only matters here, on the extracted side.
module Hydra.Protocol.Reference where

open import Agda.Builtin.Bool
open import Agda.Builtin.Nat
open import Agda.Builtin.List

-- ── concrete boundary types, bound to clean Haskell types at extraction ───────────────────

-- Close redeemer selector (the CloseType union, payload-free at this layer).
data CloseTagᶜ : Set where
  closeInitialᶜ closeAnyᶜ closeUnusedᶜ closeUsedᶜ : CloseTagᶜ
{-# FOREIGN GHC data HsCloseTag = CloseInitialT | CloseAnyT | CloseUnusedT | CloseUsedT
                   deriving (Eq, Show) #-}
{-# COMPILE GHC CloseTagᶜ = data HsCloseTag (CloseInitialT | CloseAnyT | CloseUnusedT | CloseUsedT) #-}

-- The fields of the input (Open) datum the decidable close checks read.
record Openᶜ : Set where
  constructor mkOpenᶜ
  field
    versionO : Nat
    cpO      : Nat
{-# FOREIGN GHC data HsOpen = MkOpen Integer Integer deriving (Eq, Show) #-}
{-# COMPILE GHC Openᶜ = data HsOpen (MkOpen) #-}

-- The fields of the produced (Closed) datum the decidable close checks read.
record Closedᶜ : Set where
  constructor mkClosedᶜ
  field
    versionC      : Nat
    cpC           : Nat
    snapshotC     : Nat
    contesterLenC : Nat
    tfinalC       : Nat   -- the recorded contestation deadline (POSIXTime ms)
{-# FOREIGN GHC data HsClosed = MkClosed Integer Integer Integer Integer Integer
                   deriving (Eq, Show) #-}
{-# COMPILE GHC Closedᶜ = data HsClosed (MkClosed) #-}

-- Injected operations: the conjuncts the decidable layer does not model - crypto/value/
-- accumulator. Supplied as a Haskell function (mocked = const True in the differential test).
record Ops : Set where
  field
    closeCryptoOK : Openᶜ → Closedᶜ → CloseTagᶜ → Bool
open Ops public

-- ── small decidable helpers over Nat/Bool ─────────────────────────────────────────────────

infixr 6 _&&_
_&&_ : Bool → Bool → Bool
true  && b = b
false && _ = false

infixr 5 _||_
_||_ : Bool → Bool → Bool
true  || _ = true
false || b = b

_==ᵇ_ : Nat → Nat → Bool
zero    ==ᵇ zero    = true
zero    ==ᵇ (suc _) = false
(suc _) ==ᵇ zero    = false
(suc m) ==ᵇ (suc n) = m ==ᵇ n

_≤ᵇ_ : Nat → Nat → Bool
zero    ≤ᵇ _       = true
(suc _) ≤ᵇ zero    = false
(suc m) ≤ᵇ (suc n) = m ≤ᵇ n

_<ᵇ_ : Nat → Nat → Bool
m <ᵇ n = (suc m) ≤ᵇ n

-- builtin-based ≤ (native at extraction): `a ≤ b ⟺ a < b + 1`, on the BUILTIN strict `_<_` and `suc`
-- (no extra import, no hand-rolled `not`). Used for the "posted before the deadline" conjuncts
-- (`hi ≤ tfinal` / `hi ≤ tRecover`), whose POSIXTime-ms operands are far too large for the structural
-- `_≤ᵇ_` (O(n) unary recursion). Its reflection lemma is PROVED (not postulated) from `<ᴮ-sound`.
_≤ᴮ_ : Nat → Nat → Bool
a ≤ᴮ b = a < suc b

-- Boolean conditional (hand-rolled to keep the extractable module self-contained over Agda.Builtin;
-- used for the contest conditional deadline-update rule). Extracts to a clean GHC `case`.
if_then_else_ : {A : Set} → Bool → A → A → A
if true  then a else _ = a
if false then _ else b = b

-- ── the decidable close checker ───────────────────────────────────────────────────────────
-- Mirrors the decidable, unit-robust conjuncts of `closeValid` (OnChain.lagda.typ):
--   • version preserved (Open.v ≡ Closed.v), on the structural `_==ᵇ_` (versions are small), and
--     the contestation period preserved, on the BUILTIN `_==_`: a ContestationPeriod is POSIXTime
--     MILLISECONDS (60_000 at the one-minute default), and `_==ᵇ_` is unary `suc`/`zero` recursion,
--     which MAlonzo compiles to that many Integer decrements per call
--   • contesters initialised to [] (length 0)
--   • closeInitial ⇒ Open.v ≡ 0 ∧ Closed.s ≡ 0   (the η ≡ accUTxO ∅ part is in `Ops`)
--   • closeAny    ⇒ 0 < Closed.s
--   • the recorded deadline is the tx upper validity bound + the contestation period: tfinal ≡
--     validityHi + cp (`closeDeadlineOK`, Plutus `checkDeadline`/`makeContestationDeadline`). Uses the
--     BUILTIN `_==_` (native Integer eq) and `_+_`: the values are POSIXTime ms, far too large for the
--     structural `_==ᵇ_` (which is O(n) unary recursion). `validityHi` is the tx upper bound in ms.
--   • the validity range is bounded so the deadline is at most one period ahead: `hi ∸ lo ≤ cp`
--     (`validityBounded`, §5.6); uses the BUILTIN truncated `_-_` and `_≤ᴮ_` (POSIXTime ms). `validityLo`
--     is the tx LOWER bound in ms.
-- The remaining crypto/value conjuncts are injected (mock).
closeRefᵇ : Ops → Openᶜ → Closedᶜ → CloseTagᶜ → Nat → Nat → Bool
closeRefᵇ ops o c tag validityHi validityLo =
      (Openᶜ.versionO o ==ᵇ Closedᶜ.versionC c)
   && (Openᶜ.cpO o == Closedᶜ.cpC c)
   && (Closedᶜ.contesterLenC c ==ᵇ zero)
   && initialOK tag
   && anyOK tag
   && closeCryptoOK ops o c tag
   && (Closedᶜ.tfinalC c == (validityHi + Openᶜ.cpO o))
   && ((validityHi - validityLo) ≤ᴮ Openᶜ.cpO o)
  where
    initialOK : CloseTagᶜ → Bool
    initialOK closeInitialᶜ = (Openᶜ.versionO o ==ᵇ zero) && (Closedᶜ.snapshotC c ==ᵇ zero)
    initialOK _             = true
    anyOK : CloseTagᶜ → Bool
    anyOK closeAnyᶜ = zero <ᵇ Closedᶜ.snapshotC c
    anyOK _         = true

-- ══ increment / decrement ═════════════════════════════════════════════════════════════════
-- The single decidable conjunct of `incrementValid`/`decrementValid` is the version
-- discipline: the produced Open datum carries `suc v` (transition `Open … v … ⟶ Open … (suc v)`),
-- which the validator enforces as `VersionNotIncremented`. Crypto/value are injected.

-- The version fields of the input/produced Open datums, plus the lovelace (ada) amounts the
-- value-conservation check needs: `adaIn`/`adaOut` are the head input/output lovelace, `adaDelta`
-- the deposit (increment) lovelace. (The full multi-asset `Value` is not extractable; lovelace -
-- a plain Integer - is the boundary-friendly component the differential test can supply for real.)
record IncIOᶜ : Set where
  constructor mkIncIOᶜ
  field
    versionIn  : Nat
    versionOut : Nat
    adaIn      : Nat
    adaDelta   : Nat
    adaOut     : Nat
    nonAdaIn   : Nat   -- total NON-ada token quantity of the head input  (`nonAdaOf headValueIn`)
    nonAdaDelta : Nat  -- total non-ada quantity of the deposit / decommit (`nonAdaOf depositsValue` / `decommitValue`)
    nonAdaOut  : Nat   -- total non-ada token quantity of the head output (`nonAdaOf headValue`)
    depositIdxI : Nat  -- increment only: output index of the claimed deposit out-ref (`txOutRefIdx`; must be 0)
    numDecOutsI : Nat  -- decrement only: count of MATERIALIZED decommit outputs (`take m (tail outputs)`; must be ≥ 1)
{-# FOREIGN GHC data HsIncIO = MkIncIO Integer Integer Integer Integer Integer Integer Integer Integer Integer Integer
                   deriving (Eq, Show) #-}
{-# COMPILE GHC IncIOᶜ = data HsIncIO (MkIncIO) #-}

record OpsInc : Set where
  field incCryptoOK : IncIOᶜ → Bool
open OpsInc public

-- increment: version bumps (`VersionNotIncremented`) AND head value grows by the deposit
-- (`mustPreserveValue`): on the lovelace component, adaIn + adaDelta ≡ adaOut. Crypto injected.
-- The lovelace equality uses the BUILTIN `_==_` (extracts to native Integer equality): the
-- structural `_==ᵇ_` is O(n) unary recursion, which is pathological on lovelace-scale values
-- (millions), so it must NOT be used here. The version bump stays on `_==ᵇ_` (versions are small).
-- The claimed-deposit first-output rule (`depositIdxI ==ᵇ 0`, §5.4): κ# binds a deposit by its
-- transaction id, so sibling outputs of that same transaction would otherwise be interchangeable
-- under one signature. Structural `_==ᵇ_` (the index is 0 or tiny).
incRefᵇ : OpsInc → IncIOᶜ → Bool
incRefᵇ ops i =
     (IncIOᶜ.versionOut i ==ᵇ suc (IncIOᶜ.versionIn i))
  && (IncIOᶜ.depositIdxI i ==ᵇ 0)
  && ((IncIOᶜ.adaIn i + IncIOᶜ.adaDelta i) == IncIOᶜ.adaOut i)
  && ((IncIOᶜ.nonAdaIn i + IncIOᶜ.nonAdaDelta i) == IncIOᶜ.nonAdaOut i)
  && incCryptoOK ops i

-- decrement: same transition shape (version bumps) AND head value SHRINKS by the decommit
-- (`mustDecreaseValue`): on the lovelace component, adaOut + adaDelta ≡ adaIn (head output + the
-- decommitted outputs ≡ head input). Note the equation differs from increment's (which grows): here
-- the deposit field `adaDelta` carries the decommit lovelace and the head INPUT is the larger side.
-- Uses the BUILTIN `_==_` (native Integer equality) on the lovelace, as in `incRefᵇ`. Crypto injected.
-- The at-least-one-decommit-output rule (`0 <ᵇ numDecOutsI`, §5.5): counted on the outputs actually
-- materialized (`take m (tail outputs)` truncates silently), not the redeemer's m. Increment and
-- decrement verify the same signed message, so with no decommit outputs an increment snapshot's
-- signature would authorize a decrement that adopts its accumulator while no deposit is spent.
decRefᵇ : OpsInc → IncIOᶜ → Bool
decRefᵇ ops i =
     (IncIOᶜ.versionOut i ==ᵇ suc (IncIOᶜ.versionIn i))
  && (0 <ᵇ IncIOᶜ.numDecOutsI i)
  && ((IncIOᶜ.adaOut i + IncIOᶜ.adaDelta i) == IncIOᶜ.adaIn i)
  && ((IncIOᶜ.nonAdaOut i + IncIOᶜ.nonAdaDelta i) == IncIOᶜ.nonAdaIn i)
  && incCryptoOK ops i

-- ══ contest ═══════════════════════════════════════════════════════════════════════════════
-- Decidable conjuncts of `contestValid` (transition `Closed … v s … C … ⟶ Closed … v s' … (kh ∷ C)`):
--   • version preserved (vIn ≡ vOut)
--   • snapshot strictly increases (sIn < sOut), the validator's `TooOldSnapshot`
--   • exactly one contester appended (contesterLenOut ≡ suc contesterLenIn)
-- Crypto/value/deadline are injected.
record ContestIOᶜ : Set where
  constructor mkContestIOᶜ
  field
    versionInK      : Nat
    versionOutK     : Nat
    snapIn          : Nat
    snapOut         : Nat
    contesterLenIn  : Nat
    contesterLenOut : Nat
    tfinalK         : Nat   -- the (input) recorded contestation deadline (POSIXTime ms)
    validityHiK     : Nat   -- the contest tx's upper validity bound (POSIXTime ms)
    tfinalOutK      : Nat   -- the PRODUCED datum's recorded deadline tfinal' (POSIXTime ms)
    numPartiesK     : Nat   -- n: the number of parties (from the head datum)
    cpK             : Nat   -- the contestation period T (added when not all parties have contested)
{-# FOREIGN GHC data HsContestIO = MkContestIO Integer Integer Integer Integer Integer Integer Integer Integer Integer Integer Integer
                   deriving (Eq, Show) #-}
{-# COMPILE GHC ContestIOᶜ = data HsContestIO (MkContestIO) #-}

record OpsContest : Set where
  field contestCryptoOK : ContestIOᶜ → Bool
open OpsContest public

-- Decidable contest conjuncts: version preserved, snapshot strictly increases, one contester appended,
-- posted before the deadline (`validityHi ≤ᴮ tfinal`), AND the conditional deadline-UPDATE rule (§5.7,
-- Plutus `makeContestationDeadline`): tfinal' = tfinal if EVERY party has now contested
-- (contesterLenOut ≡ n), else tfinal + cp. The count test uses the structural `_==ᵇ_` (small n); the
-- deadline arithmetic/equality use the BUILTIN `_+_`/`_==_` (POSIXTime ms). Crypto/value injected.
contestRefᵇ : OpsContest → ContestIOᶜ → Bool
contestRefᵇ ops c =
      (ContestIOᶜ.versionInK c ==ᵇ ContestIOᶜ.versionOutK c)
   && (ContestIOᶜ.snapIn c <ᵇ ContestIOᶜ.snapOut c)
   && (ContestIOᶜ.contesterLenOut c ==ᵇ suc (ContestIOᶜ.contesterLenIn c))
   && (ContestIOᶜ.validityHiK c ≤ᴮ ContestIOᶜ.tfinalK c)
   && (ContestIOᶜ.tfinalOutK c ==
        (if (ContestIOᶜ.contesterLenOut c ==ᵇ ContestIOᶜ.numPartiesK c)
         then ContestIOᶜ.tfinalK c
         else (ContestIOᶜ.tfinalK c + ContestIOᶜ.cpK c)))
   && contestCryptoOK ops c

-- ══ fanout / finalPartialFanout ═══════════════════════════════════════════════════════════
-- The decidable conjuncts of `fanoutValid`/`finalPartialFanoutValid`:
--   • all `n+1` head tokens burned (`burnAllTokensOK`: `burnedCount == n+1`, the mirror of the init
--     mint count) - BUILTIN `_==_` (a mutation could inject a large burn quantity);
--   • posted strictly AFTER the deadline (`tfinal < lo`, the mirror of the recover after-deadline) -
--     BUILTIN `_<_` (POSIXTime ms). Accumulator membership / value conservation are injected.
-- NB no `0 < m` conjunct: the FULL fanout permits m = 0 (finalising an empty head), so the reference
-- must not reject it (it would contradict the relaxed νHead `headIsFinalizedWith`). The `numOutputsF`
-- field is supplied for the differential but not gated. (Partial fanout's `0 < m` is enforced
-- by its own validator guard, not modelled at this shared checker.)
record Fanoutᶜ : Set where
  constructor mkFanoutᶜ
  field
    numOutputsF  : Nat   -- m: number of distributed outputs
    burnedCountF : Nat   -- total head-policy tokens burned (negated mint quantity)
    numPartiesF  : Nat   -- n (from the head datum)
    tfinalF      : Nat   -- the recorded contestation deadline (POSIXTime ms)
    validityLoF  : Nat   -- the fanout tx's lower validity bound (POSIXTime ms)
{-# FOREIGN GHC data HsFanout = MkFanout Integer Integer Integer Integer Integer
                   deriving (Eq, Show) #-}
{-# COMPILE GHC Fanoutᶜ = data HsFanout (MkFanout) #-}

record OpsFanout : Set where
  field fanoutCryptoOK : Fanoutᶜ → Bool
open OpsFanout public

fanoutRefᵇ : OpsFanout → Fanoutᶜ → Bool
fanoutRefᵇ ops f =
     (Fanoutᶜ.burnedCountF f == suc (Fanoutᶜ.numPartiesF f))
  && (Fanoutᶜ.tfinalF f < Fanoutᶜ.validityLoF f)
  && fanoutCryptoOK ops f

-- ══ deposit recover (νDeposit, Recover redeemer) ══════════════════════════════════════════════
-- The decidable conjunct of `recoverValid` (deposit.ak's Recover arm, §5.3.2): the recover tx is
-- posted strictly AFTER the recover deadline - txValidityMin > tRecover, i.e. `tRecover < lo`. Uses
-- the BUILTIN `_<_` (native Integer `<` at extraction): the deadline is a POSIXTime in milliseconds,
-- far too large for the structural `_<ᵇ_` (O(n) unary recursion), exactly as on the close deadline.
-- The recovered-outputs hash equality (deposit.ak `recover_outputs`, the serialisation-hash match) is
-- crypto/serialisation and is injected (mock), as the close/inc crypto conjuncts are.
record RecoverIOᶜ : Set where
  constructor mkRecoverIOᶜ
  field
    tRecoverR     : Nat   -- the deposit datum's recover deadline (POSIXTime ms)
    validityLoR   : Nat   -- the recover tx's lower validity bound (POSIXTime ms)
    depositCountR : Nat   -- number of νDeposit-governed inputs (deposit.ak `single_deposit`; must be 1)
{-# FOREIGN GHC data HsRecoverIO = MkRecoverIO Integer Integer Integer deriving (Eq, Show) #-}
{-# COMPILE GHC RecoverIOᶜ = data HsRecoverIO (MkRecoverIO) #-}

record OpsRecover : Set where
  field recoverHashOK : RecoverIOᶜ → Bool
open OpsRecover public

-- The single-deposit rule (`depositCountR ==ᵇ 1`, §5.3): the recovered outputs are the tx's first m
-- outputs, shared by every deposit input, so two deposits whose C hashes alike would both accept one
-- output set, freeing the second's value. Structural `_==ᵇ_` (the count is tiny).
recoverRefᵇ : OpsRecover → RecoverIOᶜ → Bool
recoverRefᵇ ops r =
     (RecoverIOᶜ.tRecoverR r < RecoverIOᶜ.validityLoR r)
  && (RecoverIOᶜ.depositCountR r ==ᵇ 1)
  && recoverHashOK ops r

-- ══ init (μHead minting policy: token COUNT + PLACEMENT) ══════════════════════════════════════
-- The decidable conjuncts of `initValid` / the μHead policy (`HeadTokens.validateTokensMinting`):
--   • the tx MINTS exactly `n + 1` tokens of the head policy (one ST + one PT per party,
--     `checkNumberOfTokens`: `mintedTokenCount == nParties + 1`) - `mintedCountM`;
--   • the n+1 tokens are PLACED in the head output: the ST is present (`stQtyM == 1`) AND the head
--     output carries exactly n+1 head-policy tokens (`headTokenCountM == n+1`). Mint count + placed
--     count together pin that every minted token lands in the head output (the value-map API the spec
--     abstracts over). All BUILTIN `_==_` (counts are small but a mutation could inject a
--     large quantity). The remaining μHead checks - seed-input spent and the datum `headId`/`seed`
--     binding - stay injected (mock); a hand-reviewed / type-encoded boundary. (Naming the individual
--     PTs is out of reach: the head datum abstracts the per-party keys into `hk`/`n`.)
record MintIOᶜ : Set where
  constructor mkMintIOᶜ
  field
    numPartiesM     : Nat   -- n: the number of parties (from the head datum)
    mintedCountM    : Nat   -- the head policy's total minted token quantity
    stQtyM          : Nat   -- quantity of the ST in the head output (should be 1)
    headTokenCountM : Nat   -- number of head-policy tokens in the head output (should be n+1)
{-# FOREIGN GHC data HsMintIO = MkMintIO Integer Integer Integer Integer deriving (Eq, Show) #-}
{-# COMPILE GHC MintIOᶜ = data HsMintIO (MkMintIO) #-}

record OpsInit : Set where
  field initPlacementOK : MintIOᶜ → Bool
open OpsInit public

initRefᵇ : OpsInit → MintIOᶜ → Bool
initRefᵇ ops m =
     (MintIOᶜ.mintedCountM m == suc (MintIOᶜ.numPartiesM m))
  && (MintIOᶜ.stQtyM m == 1)
  && (MintIOᶜ.headTokenCountM m == suc (MintIOᶜ.numPartiesM m))
  && initPlacementOK ops m

-- ══ deposit claim (νDeposit, Claim redeemer) ══════════════════════════════════════════════════
-- The decidable conjuncts of the deposit.ak Claim arm (§5.2): the increment tx collecting the
-- deposit is posted BEFORE the recover deadline - txValidityMax ≤ tRecover, i.e.
-- `validityHi ≤ᴮ tRecover` (BUILTIN-based `_≤ᴮ_`, POSIXTime ms); the own-head binding
-- (`depositClaimedBy`, half of deposit.ak `expect_increment_redeemer`): the deposit datum's head id
-- equals the head being spent - head ids are hashes, represented as the Integers `depositCidC` /
-- `headCidC` (a deterministic encoding supplied by the test) and compared with the BUILTIN `_==_`
-- (native Integer eq; the encodings may be large); AND the Increment-redeemer coupling (the other
-- half): the redeemer SPENDING the located head input has constructor index 0, the index pinned for
-- `Increment` by HeadState.hs's `makeIsDataIndexed` (deposit.ak `is_head_increment`). The boundary
-- carries that OBSERVED index (`headRedeemerIdxC`), read from the tx's redeemer map exactly as
-- deposit.ak reads it. Nothing in the Claim arm stays injected: locating the head input by its ST is
-- the projection's job (deposit.ak's `list.find`), mirrored on the Haskell side.
record ClaimIOᶜ : Set where
  constructor mkClaimIOᶜ
  field
    tRecoverC        : Nat   -- the deposit datum's recover deadline (POSIXTime ms)
    -- The node caps this bound at tRecoverC and rounds down to a slot boundary.
    -- An exclusive bound at most the chain-tip slot plus one is rejected before submission.
    validityHiC      : Nat   -- the claim (increment) tx's upper validity bound (POSIXTime ms)
    depositCidC      : Nat   -- the deposit datum's head id, encoded as an Integer
    headCidC         : Nat   -- the spent head's id, encoded as an Integer
    headRedeemerIdxC : Nat   -- constructor index of the redeemer spending the head input
    claimedRefCodeC  : Nat   -- out-ref the head's Increment redeemer claims, encoded as an Integer
    ownRefCodeC      : Nat   -- out-ref of the deposit input being validated, encoded as an Integer
{-# FOREIGN GHC data HsClaimIO = MkClaimIO Integer Integer Integer Integer Integer Integer Integer
                   deriving (Eq, Show) #-}
{-# COMPILE GHC ClaimIOᶜ = data HsClaimIO (MkClaimIO) #-}

-- The claims-this-deposit coupling (`claimedRefCodeC == ownRefCodeC`, §5.2, the second half of
-- deposit.ak `expect_increment_redeemer`): the head input's Increment redeemer must claim the very
-- deposit being spent, else a legitimate increment could carry additional deposit inputs whose
-- value enters the head without any snapshot crediting it. Encodings may be large: BUILTIN `_==_`.
claimRefᵇ : ClaimIOᶜ → Bool
claimRefᵇ c =
     (ClaimIOᶜ.validityHiC c ≤ᴮ ClaimIOᶜ.tRecoverC c)
  && (ClaimIOᶜ.depositCidC c == ClaimIOᶜ.headCidC c)
  && (ClaimIOᶜ.headRedeemerIdxC c == 0)
  && (ClaimIOᶜ.claimedRefCodeC c == ClaimIOᶜ.ownRefCodeC c)

-- ══ participant signature (shared: close / contest / increment / decrement) ════════════════════
-- The §5.4–5.7 `mustBeSignedByParticipant` check, a fully-extractable conjunct of its own
-- (no injected Ops): SOME transaction signer holds a participation token in
-- the head value. Both sides are Integer-encoded key-hashes - `signerCodesS` the tx's signing key-hashes
-- (txInfoSignatories), `ptCodesS` the names of the participation tokens carried by the head value (a PT's
-- token name IS a participant's key-hash) - and the check is that the two lists OVERLAP. The differential
-- supplies both lists from the real tx with the SAME hash→Integer encoding, so a non-participant signer
-- (the validator's `SignerIsNotAParticipant`) makes the lists disjoint and the reference reject. Uses the
-- BUILTIN `_==_` (key-hash encodings are large).
elemᵇ : Nat → List Nat → Bool
elemᵇ _ []       = false
elemᵇ x (y ∷ ys) = (x == y) || elemᵇ x ys

anySharedᵇ : List Nat → List Nat → Bool
anySharedᵇ []       _  = false
anySharedᵇ (x ∷ xs) ys = elemᵇ x ys || anySharedᵇ xs ys

record SignerIOᶜ : Set where
  constructor mkSignerIOᶜ
  field
    signerCodesS : List Nat   -- Integer-encoded key-hashes of the tx signers (txInfoSignatories)
    ptCodesS     : List Nat   -- Integer-encoded names of the participation tokens in the head value
{-# FOREIGN GHC data HsSignerIO = MkSignerIO [Integer] [Integer] deriving (Eq, Show) #-}
{-# COMPILE GHC SignerIOᶜ = data HsSignerIO (MkSignerIO) #-}

participantSignedRefᵇ : SignerIOᶜ → Bool
participantSignedRefᵇ s = anySharedᵇ (SignerIOᶜ.signerCodesS s) (SignerIOᶜ.ptCodesS s)

-- ══ per-asset value conservation (increment / decrement) ══════════════════════════════════════
-- The finer companion to the `adaOf`/`nonAdaOf` TOTALS checked by `incRefᵇ`/`decRefᵇ`. Given each native
-- asset's (qIn, qDelta, qOut), i.e. its quantity in the head input, the delta (deposit on increment
-- / decommit on decrement) and the head output: every asset must conserve qIn + qDelta == qOut. (For the
-- decrement direction the caller supplies (qOut, qDelta, qIn) so the same sum-check applies.) Catches a
-- SELECTIVE single-token siphon that leaves the two scalar totals balanced. Each quantity is a
-- (non-negative) per-asset amount (`quantityOfᴺ`); BUILTIN `_==_` per asset (amounts may be large).
record AssetIOᶜ : Set where
  constructor mkAssetIOᶜ
  field
    qInA    : Nat
    qDeltaA : Nat
    qOutA   : Nat
{-# FOREIGN GHC data HsAssetIO = MkAssetIO Integer Integer Integer deriving (Eq, Show) #-}
{-# COMPILE GHC AssetIOᶜ = data HsAssetIO (MkAssetIO) #-}

perAssetConservedᵇ : List AssetIOᶜ → Bool
perAssetConservedᵇ []       = true
perAssetConservedᵇ (a ∷ as) =
  ((AssetIOᶜ.qInA a + AssetIOᶜ.qDeltaA a) == AssetIOᶜ.qOutA a) && perAssetConservedᵇ as

-- ══ no mint / no burn (shared: close / contest / increment / decrement) ════════════════════════
-- The `mustNotMintOrBurn` conjunct (Util.hs, a premise of checkClose/checkContest/checkIncrement/
-- checkDecrement): the tx mints AND burns nothing (`isZero minted && isZero burned`). The differential
-- supplies the number of NON-ZERO asset entries in `txInfoMint`; that value is empty exactly when the
-- count is 0. Structural `_==ᵇ_` (an entry count is small). No injected Ops: a minting/burning mutation
-- makes the count positive and the reference rejects.
noMintRefᵇ : Nat → Bool
noMintRefᵇ k = k ==ᵇ zero

-- ══ referenced output is spent (increment claimed deposit / init seed) ══════════════════════════
-- `claimedDepositIsSpent` (checkIncrement) / `seedInputIsConsumed` (μHead validateTokensMinting): a
-- referenced out-ref is among the tx's spent inputs. The differential supplies the referenced out-ref and
-- the list of the tx's input out-refs, both under ONE deterministic Integer encoding, and checks
-- membership (reusing `elemᵇ`, whose `_==_` is the BUILTIN; the encodings may be large). No injected Ops:
-- spending a different deposit / dropping the seed makes the ref absent and the reference rejects.
refSpentᵇ : Nat → List Nat → Bool
refSpentᵇ r rs = elemᵇ r rs

-- ══ non-final partial fanout (FanoutProgress → FanoutProgress) ══════════════════════════════════
-- The decidable conjuncts of `partialFanoutValid` (νHead `checkPartialFanout`, the intermediate batch):
--   • at least one output is distributed (`mustHaveOutputs`: 0 < m, §5.8 no zero-output batch) -
--     structural `_<ᵇ_` (m is small); UNLIKE the FULL fanout (which permits m = 0 to finalise an empty
--     head), the partial path forbids m = 0, so this IS gated here;
--   • posted strictly AFTER the deadline (`afterContestationDeadline`: tfinal < lo) - BUILTIN `_<_`
--     (POSIXTime ms), the same after-deadline check as the recover / full fanout.
-- The anti-theft `mustConserveValue` (value) and `checkCRSAndMembership` / `mustNotBeLastBatch`
-- (accumulator) conjuncts are crypto/abstract and not modelled; the `mustNotMintOrBurn` conjunct is the
-- shared `noMintRefᵇ` (the differential ANDs it). No injected Ops.
partialFanoutRefᵇ : Nat → Nat → Nat → Bool
partialFanoutRefᵇ m tfinal lo = (zero <ᵇ m) && (tfinal < lo)

-- ══ value preservation (close / contest mustPreserveHeadValue) ══════════════════════════════════
-- The decidable conjunct of closeValid/contestValid `valuePreserved` (headValueIn ≡ headValue, the
-- validator's `mustPreserveHeadValue` EXACT `==`): the ada AND the non-ada totals are unchanged in→out.
-- BUILTIN `_==_` (ada/token totals can be lovelace-scale, far too large for the structural `_==ᵇ_`).
-- Bridged from the `valuePreserved` field via `cong adaOf`/`cong nonAdaOf` + `==-sound` (no injectivity,
-- no new postulate).
valuePreservedᵇ : Nat → Nat → Nat → Nat → Bool
valuePreservedᵇ adaIn adaOut nonAdaIn nonAdaOut = (adaIn == adaOut) && (nonAdaIn == nonAdaOut)

-- ══ contest parameter preservation (contest mustNotChangeParameters: headId + contestationPeriod) ══
-- The decidable scalar half of the contest `mustNotChangeParameters`: the produced datum keeps the same
-- head id and contestation period (headId' == headId, cp' == cp). BUILTIN `_==_` (cp is a POSIXTime-scale
-- period; the head id is a hash encoded as an Integer). Bridged from the contest transition, whose produced
-- `Closed` reuses the same `cid`/`cp` binders, so the bridge is `refl`-based (`cong cidToNat` + `==-sound`,
-- no injectivity, no new postulate beyond the existing `cidToNat` encoding). The `parties` half stays a
-- documented boundary: the spec abstracts the party LIST into a count `n`, so a same-count party swap is
-- below this model's granularity.
contestParamsᵇ : Nat → Nat → Nat → Nat → Bool
contestParamsᵇ cidIn cidOut cpIn cpOut = (cidIn == cidOut) && (cpIn == cpOut)

-- ══ init datum head-id binding (μHead checkDatum: headId == currency) ══════════════════════════════
-- The decidable half of the μHead `checkDatum`: the head output datum declares its own policy as its head
-- id (datumHeadId == currency). BUILTIN `_==_` on the head-id Integer encodings. In the spec the produced
-- `Open` datum's head id and the policy currency are the SAME `cid` (= hash(μHead seed)), so the bridge is
-- `refl`-discharged via the existing `cidToNat` encoding (no injectivity, no new postulate). The other
-- `checkDatum` half (`seed == seedInput`) is NOT modelled (the Agda `Open` has no `headSeed` field), and the
-- `cid = hash(μHead seed)` binding stays the injected (hash) boundary.
initHeadIdᵇ : Nat → Nat → Bool
initHeadIdᵇ datumHeadId currency = datumHeadId == currency

-- ══ μHead token burning (Burn redeemer, §5.1) ═══════════════════════════════════════════════════
-- The μHead policy's Burn arm (`validateTokensBurning`): the mint field must carry head-policy
-- entries and ALL of them must be negative (burn-only). Modelled as the counts of the positive and
-- negative head-policy mint entries: accept iff no positive entry exists AND at least one negative
-- one does (the real policy rejects a mint map without head-policy entries, mirrored by `0 < burned`;
-- zero-quantity entries are not representable in canonical ledger values, a documented domain note).
-- Fully extractable (no injected Ops). WHICH burns are legitimate is νHead's concern (the fan-out
-- family's n+1 burn count); μHead only guarantees a burn-only mint field. BUILTIN `_==_`/`_<_`.
record BurnIOᶜ : Set where
  constructor mkBurnIOᶜ
  field
    mintedCountB : Nat   -- head-policy mint entries with positive quantity
    burnedCountB : Nat   -- head-policy mint entries with negative quantity (counted positively)
{-# FOREIGN GHC data HsBurnIO = MkBurnIO Integer Integer deriving (Eq, Show) #-}
{-# COMPILE GHC BurnIOᶜ = data HsBurnIO (MkBurnIO) #-}

burnRefᵇ : BurnIOᶜ → Bool
burnRefᵇ b = (BurnIOᶜ.mintedCountB b == 0) && (0 < BurnIOᶜ.burnedCountB b)

-- ══ extraction surface: the stable Haskell names ═══════════════════════════════════════════════
-- MAlonzo mangles every Agda name and appends a definition-order index (`closeRefᵇ` becomes
-- `d_closeRef'7495'_98`), so any *additive* edit above renumbers everything after it. A shim that
-- imports the mangled names therefore needs hand-editing after an unrelated change, and, worse, two
-- checkers of the same Haskell type can be silently swapped while still compiling.
--
-- `COMPILE GHC … as …` names the exported binding in *this* source instead. The names below are the
-- contract with `Hydra.Agda.Reference`; the indices are an implementation detail of the extractor.
--
-- `as` accepts only functions whose argument types are all FFI-translatable, so the seven checkers
-- taking an injected-`Ops` record are re-exposed with the mock as a plain function argument. The
-- records stay an Agda-side convenience and never cross the boundary.

closeRefᴴ : (Openᶜ → Closedᶜ → CloseTagᶜ → Bool)
          → Openᶜ → Closedᶜ → CloseTagᶜ → Nat → Nat → Bool
closeRefᴴ mock = closeRefᵇ (record { closeCryptoOK = mock })

incRefᴴ : (IncIOᶜ → Bool) → IncIOᶜ → Bool
incRefᴴ mock = incRefᵇ (record { incCryptoOK = mock })

decRefᴴ : (IncIOᶜ → Bool) → IncIOᶜ → Bool
decRefᴴ mock = decRefᵇ (record { incCryptoOK = mock })

contestRefᴴ : (ContestIOᶜ → Bool) → ContestIOᶜ → Bool
contestRefᴴ mock = contestRefᵇ (record { contestCryptoOK = mock })

fanoutRefᴴ : (Fanoutᶜ → Bool) → Fanoutᶜ → Bool
fanoutRefᴴ mock = fanoutRefᵇ (record { fanoutCryptoOK = mock })

recoverRefᴴ : (RecoverIOᶜ → Bool) → RecoverIOᶜ → Bool
recoverRefᴴ mock = recoverRefᵇ (record { recoverHashOK = mock })

initRefᴴ : (MintIOᶜ → Bool) → MintIOᶜ → Bool
initRefᴴ mock = initRefᵇ (record { initPlacementOK = mock })

{-# COMPILE GHC closeRefᴴ            as hsCheckClose            #-}
{-# COMPILE GHC incRefᴴ              as hsCheckInc              #-}
{-# COMPILE GHC decRefᴴ              as hsCheckDec              #-}
{-# COMPILE GHC contestRefᴴ          as hsCheckContest          #-}
{-# COMPILE GHC fanoutRefᴴ           as hsCheckFanout           #-}
{-# COMPILE GHC recoverRefᴴ          as hsCheckRecover          #-}
{-# COMPILE GHC initRefᴴ             as hsCheckInit             #-}
{-# COMPILE GHC claimRefᵇ            as hsCheckClaim            #-}
{-# COMPILE GHC participantSignedRefᵇ as hsCheckParticipantSigned #-}
{-# COMPILE GHC perAssetConservedᵇ   as hsCheckPerAsset         #-}
{-# COMPILE GHC noMintRefᵇ           as hsCheckNoMint           #-}
{-# COMPILE GHC refSpentᵇ            as hsCheckRefSpent         #-}
{-# COMPILE GHC partialFanoutRefᵇ    as hsCheckPartialFanout    #-}
{-# COMPILE GHC valuePreservedᵇ      as hsCheckValuePreserved   #-}
{-# COMPILE GHC contestParamsᵇ       as hsCheckContestParams    #-}
{-# COMPILE GHC initHeadIdᵇ          as hsCheckInitHeadId       #-}
{-# COMPILE GHC burnRefᵇ             as hsCheckBurn             #-}
