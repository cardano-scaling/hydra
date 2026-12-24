# Partial fanout

When a head is closed, a single `Fanout` transaction distributes the whole UTxO
set back to layer 1 at once, and that transaction has to fit under the layer 1
size and execution budgets. _Partial fanout_ lifts that ceiling: the UTxO set is
distributed over several transactions, each carrying a _subset_ of the outputs,
until the head is empty.

There are two ways to drive it:

- a plain `Fanout` distributes the whole set in one transaction where that can be
  valid at all, and otherwise drains the head automatically over as many steps as
  it takes. A head holding more outputs than the deployed CRS can verify (see
  [How much fits in one step](#how-much-fits-in-one-step)) takes the second path
  without building the single transaction, which could only be rejected
- a `PartialFanout` names the subset to distribute next, so a client decides what
  leaves the head first and in which order

```mermaid
stateDiagram-v2
    Closed --> [*] : Fanout
    Closed --> FanoutProgress : PartialFanout
    FanoutProgress --> FanoutProgress : PartialFanout
    FanoutProgress --> [*] : FinalPartialFanout
```

These are the on-chain states and the transactions between them, not client
commands: a `Fanout` command posts the single `Fanout` transaction when the whole
set fits, and otherwise walks the same `PartialFanout` path. Both terminal
transactions, `Fanout` and `FinalPartialFanout`, burn the head tokens; the
intermediate `PartialFanout` steps neither mint nor burn.

This page explains how partial fanout works under the hood. For how to drive it
from a client, see the [Selective fanout](../../how-to/selective-fanout) how-to.

## The accumulator

The head does not store the individual UTxOs on-chain while it is open. Instead
it keeps a single _commitment_ to the confirmed snapshot, a
[`HydraAccumulator`](pathname:///haddocks/hydra-tx/Hydra-Tx-Accumulator.html).

A UTxO set is turned into elements: each output is serialised to its
`BuiltinData` bytes and hashed down to one _element_, a scalar. The elements
`s₁, …, sₙ` define a polynomial

```
A(X) = (X − s₁)·(X − s₂)·…·(X − sₙ)
```

which is committed as a single `BLS12-381` G1 point `A(τ)·G1`. This point is the
_accumulator commitment_. Identical outputs hash to identical elements, so the
accumulator is a multiset and keeps their multiplicity.

The commitment stored in a closed head has to describe exactly the outputs the
head still owes, because that is what the fanout paths distribute and what the
head output's value backs. Which outputs those are depends on something not
known when a snapshot is signed: whether the snapshot's pending increment or
decrement lands on chain before the head is closed. A pending decommit stays
inside the head until its decrement lands, and a pending commit only enters the
head once its increment lands. So every snapshot carries _two_ accumulators and
the parties sign both hashes:

- the snapshot accumulator, over the snapshot UTxO plus a pending decommit:
  what the head owes while it stays at the snapshot's version
- the applied accumulator, over the snapshot UTxO plus a pending commit: what
  the head owes once the pending action has been applied on chain

With nothing pending the two are the same value. While the head is open the
`OpenDatum` carries the snapshot accumulator's hash for reference. `Close` and
`Contest` verify the signature over both hashes and store one commitment point
in the `ClosedDatum`, selected by redeemer kind: `Unused`/`Any` (the head is
still at the snapshot's version) store the snapshot accumulator, `Used` (the
pending action was applied) stores the applied one, each checked by hashing the
point and comparing against the signed hash. Storing the other candidate would
let a fanout pay out an output whose value already left the head, or leave value
no output can claim. So a whole snapshot, however many outputs it has, is pinned
on-chain by one 48-byte group element that means "still owed".

## Membership proofs

To fan out a subset `S` of the outputs, the node has to prove that `S` really was
part of the committed set. `S` defines its own polynomial
`P_S(X) = ∏(X − sᵢ)` over just the subset elements. Since every subset element
is a root of `A(X)`, `P_S(X)` divides `A(X)` exactly, leaving a quotient

```
A(X) = Q(X)·P_S(X)
```

The node commits the quotient over G1 as `Q(τ)·G1`, the _membership proof_, using
[`createMembershipProofFromUTxO`](pathname:///haddocks/hydra-tx/Hydra-Tx-Accumulator.html#v:createMembershipProofFromUTxO).
On-chain, the head validator's
[`checkMembershipPairing`](pathname:///haddocks/hydra-plutus/Hydra-Contract-CRS.html#v:checkMembershipPairing)
check verifies the KZG pairing identity

```
e(A(τ)·G1, G2) = e(Q(τ)·G1, P_S(τ)·G2)
```

If this holds, then `A(X) = Q(X)·P_S(X)`, so `S` is genuinely a subset of the
committed UTxO set.

The same pairing check runs on every fanout transaction, but only the full
`Fanout` and the closing `FinalPartialFanout` carry an explicit proof in their
redeemer. An intermediate `PartialFanout` needs no separate proof: the quotient
over the distributed subset is exactly the accumulator over the outputs that
remain, which the step has to publish in the continuing head output anyway. The
validator uses that new commitment as the proof, which both verifies membership
and forces the remaining accumulator to be correct.

Since the commitment covers exactly the owed outputs, the two terminal
transactions also require _completeness_: their proof, the quotient after
removing everything they distribute, has to be the commitment to the empty set
(the G1 generator). Leaving an owed output out of a `Fanout` or
`FinalPartialFanout` is rejected with `FanoutIncomplete` or
`FinalPartialFanoutIncomplete`, and an intermediate step that would empty the
accumulator is rejected because the last batch has to be the token-burning final
one.

## The CRS

To evaluate `P_S(τ)·G2` on-chain the validator needs the _powers of tau_ in G2:

```
[G2, τ·G2, τ²·G2, …]
```

This list is the _common reference string_ (CRS). The validator multiplies these
points by the coefficients of `P_S(X)` (a multi-scalar multiplication) to obtain
`P_S(τ)·G2`, then runs the pairing. The matching G1 powers are used off-chain to
build the proof.

The CRS is published on-chain as its own output by the same `publish-scripts`
command that publishes the head reference script, and it carries the G2 points as
its inline datum. Fanout transactions reference it as a reference input, named by
the redeemer.

The validator does not identify that reference input by its address at all: it
resolves whatever output the redeemer points at and then binds its exact datum,
by comparing a hash of the G2 points against a canonical hash compiled into the
script. Binding only the location would let an attacker supply a different CRS
whose secret they know and forge membership proofs, so the datum itself has to be
the canonical one.

:::info

Because the CRS is part of the script registry, a `hydra-node` pointed at
scripts published before the CRS existed refuses to start with a
`MissingScript "νCRS"` error. Re-publish the scripts, or use a transaction id
published for a version that includes it.

:::

## Trusted setup

The powers of tau are generated from a secret `τ` that must be known to nobody. If
anyone learned `τ` they could forge a membership proof for a subset that was never
in the head and steal funds from a closed head. That is the scope of the
assumption: the pairing check only guards fanout, and snapshot signing, the
on-chain transitions of an open head and layer 2 transaction validity do not rely
on it. The secret is never held in one place: it comes
from a _powers-of-tau ceremony_ where many participants each contribute
randomness, and the setup stays safe as long as at least one participant
discarded their part.

Hydra reuses the [32768-point setup](https://github.com/ethereum/kzg-ceremony-verifier/blob/cd73fdcf5bd060954c652e90606d46f29f0b137b/output_setups/trusted_setup_32768.json)
from the Ethereum KZG ceremony, which recorded 141,416 contributions. The setup
bytes are embedded into the binary at compile time and pinned by a SHA-256 digest,
so every node uses the same canonical CRS and the file can be verified
independently against the published ceremony output.

## Driving a fanout

A client picks _what_ leaves the head; the node decides how to cut that into
transactions.

Each `PartialFanout` client input names a subset of UTxOs. For that selection the
node:

- builds and submits the layer 1 transaction, splitting the selection over several
  transactions when it does not fit in one
- reduces the head output value by the value of the distributed outputs
- stores the commitment of the _remaining_ accumulator in the continuing head
  output's `FanoutProgressDatum`

The next step proves its subset against that remaining commitment, and so on.
Every step, partial or final, is only valid after the contestation deadline has
passed.

The chain layer chooses the batch size in
[`findFittingFanoutTx`](pathname:///haddocks/hydra-node/Hydra-Chain-Direct-Handlers.html#v:findFittingFanoutTx).
It first tries to finish the whole head when the deployed CRS allows it.
For the first partial batch it uses binary search to find the largest number of
outputs that fits the layer 1 size and script execution limits.

When a batch leaves part of the target undistributed, the node remembers the submitted
transaction ID and the number of outputs it distributed. If the next step spends
that transaction's continuing head output, the node tries the same batch size,
capped by the remaining selection and the deployed CRS. If it fits, the node
uses it without testing larger batches. Otherwise it searches smaller sizes.
A replacement selection spending the same head output also uses the hint.
This saves repeated script evaluations when outputs are similar. If later
outputs are smaller, the node may use more transactions than a fresh search
would require.

This hint lives only in memory. After a restart, a different transaction spending
the head, or completion of a selection, the next partial batch uses the full
search range. Only a transaction that passes the local checks is submitted.

The node reads the layer 1 protocol parameters at the start of each fanout step.
It uses the same limits for the preferred transaction and all smaller candidates.
Before balancing, it reads the parameters again. If they changed, the node
repeats the search with the new parameters, even when no candidate fit the old
limits. A second change stops the step without submitting a transaction.
The next fanout step starts with a fresh query. The chain can still reject
the transaction if the parameters change after the final check.

The last transaction cannot be an ordinary partial step: it must be the _final_
fanout, which distributes the rest and burns the head tokens. The node handles
that boundary itself. Once a first chunk has landed, a selection covering
everything that is left is posted as the final transaction.

Before that it cannot be: the head output still carries the `Closed` datum, which
the final fanout is not valid against. A selection covering the whole remainder
at that point is treated as a plain `Fanout` instead — which is what it means —
and takes the single-transaction or automatic-drain path above, with the node
draining whatever is left automatically. That applies both to selecting the whole
set out of a freshly closed head and to selecting the whole remainder while an
earlier selection is still in flight.

In that second case the two transactions race for the head output, and only one
of them can win. If the full fanout wins, it drains the head and the earlier step
never lands.

If the earlier step wins, the full fanout is aimed at a head output that has
moved on and cannot succeed. What the node makes of that depends on what it has
observed by the time the failure reaches it, and a rejected post is deliberately
held back for one block so the observation usually gets there first:

- it had already observed the step, so the transaction is never built: the
  failure is ignored, since the observation drives the next step anyway
- it built and submitted the transaction, and observed the step before the
  rejection came back: the client is told the post failed, and the node carries
  on draining from the observation
- it still has not observed the step: the client is told, and before any partial distribution has
  been observed the node clears its pending request and retains `Closed`

After such a revert, observing the earlier step puts the head back into
`FanoutProgress`, this time with the node waiting for a selection rather than
driving, the same as any other party's step. Further `PartialFanout` commands
drain it from there; a plain `Fanout` is refused, since the head is in
`FanoutProgress` by then.

A selection that is empty, or that is not contained in what is left, is refused
with a `CommandFailed` and changes nothing.

The node stores both pending requests and observed progress in `FanoutProgress`.
The `fanoutDatum` field distinguishes them: `DatumClosed` means only local work
is pending; `DatumFanoutProgress` means a partial distribution was observed on
chain. The protocol lifecycle stays Closed until that observation. The node
refuses plain `Fanout` while either driver is active, so further manual work
uses `PartialFanout`. A failed initiating post can clear pending local work;
it cannot undo an observed distribution.

Converting a closed head to fanout state preserves its chain state. Local
requests reuse that state; an observed partial distribution supplies the updated
chain state before conversion.

Checkpoints persist the current `PartialFanoutState` record, including its datum,
readiness notification flag, and candidate snapshot. Earlier checkpoint layouts
are unsupported; see the [checkpoint format change](./event-sourcing.md#schema).

The datum is independent of `distributedOutputs`.  `distributedOutputs` tracks
outputs matched by content against the node’s local snapshot. It can remain
empty after a valid partial fanout observation if the on-chain snapshot differs
from that local snapshot. The node still records `DatumFanoutProgress` and uses
it to choose subsequent transaction types. This keeps the observed phase; it
does not recover the correct remaining UTxO set. Recovery from a mismatching
snapshot or a rollback onto a divergent chain remains unsupported.

## Caveats

### Head size limit

The embedded trusted setup provides 32768 G1 powers of tau, and an accumulator over
`n` elements needs `n + 1` of them. A snapshot can therefore commit to at most
**32767** outputs, counting any pending commit or decommit alongside the UTxO set.
A requested snapshot that would exceed this is rejected with
`ReqSnUTxOSetTooLarge`, so the head cannot reach a state it would be unable to fan
out.

Snapshot construction enforces the same bound, including outputs owed by pending
commits and decommits. The optimistic local UTxO may temporarily exceed it:
`TxValid` indicates local ledger acceptance, not inclusion in the next snapshot.
Transactions that do not fit are pruned when a snapshot is applied; new deposits
that do not fit are deferred. Confirm any merges an expanding decommit relies on
before submitting it.

For a head already stalled on an older version,
[side-load the last confirmed snapshot](/docs/how-to/sideload-snapshot) on all
nodes to clear pending local state.

The same bound applies to a snapshot supplied by a client rather than by a peer.
A [side-loaded snapshot](/docs/how-to/sideload-snapshot) above the limit is
refused by the API with a `400` before it reaches the head logic, which keeps its
own backstop (`SideLoadUTxOSetTooLarge`). The check has to happen at the
boundary: an accumulator over more elements than the setup supports has no
computable commitment at all, and the node forces that commitment as soon as it
logs, echoes or signature-checks the snapshot.

### Pending transaction payloads

After a snapshot request, a node keeps only the bodies of its remaining
optimistic transactions and of the request's decommit. If a pending snapshot gets
no new signature for a while, its leader resends the `ReqSn`, its `ReqTx` bodies
and its `AckSn`, waiting longer after each retry. Followers keep requested bodies
until validation, also across a restart, and answer a repeated request with their
`AckSn`. Older leaders do not resend, so upgrade all parties first.

This does not recover a transaction that the next leader lost before proposing a
snapshot, which needs resubmission. It also does not help a follower that missed
another party's `AckSn` after the leader confirmed, which needs a
[side-loaded snapshot](/docs/how-to/sideload-snapshot).

### How much fits in one step

Two separate limits bound a single fanout transaction:

- the layer 1 transaction size and script execution budget, which is what binds
  in practice. See the [transaction costs](pathname:///benchmarks/transaction-cost)
  benchmarks for the measured chunk sizes
- the length of the deployed CRS. Verifying a subset of `N` outputs needs `N + 1`
  G2 points, and the CRS output currently carries 30 of them (`defaultItems`), so
  no step can distribute more than **29** outputs regardless of budget. The head
  validator is compiled against the hash of that CRS and rejects any other one, so
  raising this means re-publishing the CRS output with more points _and_
  recompiling the scripts, up to the 65 G2 points the trusted setup provides

### UTxO sizing

Every fanned-out output has to satisfy the layer 1 min-UTxO rule, so the head must
hold enough ada to back each output it will produce. Outputs that carry native
tokens are larger, cost more to verify, and so fewer of them fit per step.

### Who pays

The party that issues a step submits and pays for that layer 1 transaction. Only
the node that issued a command advances the fanout, so if it goes offline any other
party can resume by issuing `PartialFanout` for the remaining set.

### Ada overhead

A head output always holds a bit of ada beyond the sum of its layer 2 UTxOs, the
`headAdaOverhead`. This is the min-UTxO overhead of the head output itself. It is
set once at init time and stays invariant for the head's lifetime, propagated
unchanged through `Close` and every fanout step so that value conservation checks
line up. The final fanout accounts for it separately from the distributed outputs,
which returns it to the party that submits that last transaction.

### Unburned tokens

:::caution

Partial fanout does not fully solve the [unburned-token stuck-head problem](https://github.com/cardano-scaling/hydra/issues/2334),
see also [known issues](../../known-issues).

Every fanout transaction balances the head output value exactly: nothing can be
distributed that the head output does not hold, and the final transaction has to
empty it, so everything left must either go into a distributed output or be burned
(the ada overhead above being the one exception). Native tokens can fail either
half of that.

A token minted inside the head exists on layer 2 but never entered the head output
on layer 1, so any step selecting the UTxO carrying it cannot balance. The other
outputs still fan out normally, but that one never does, and since the last
transaction has to distribute everything that is left, the head cannot be finalized.

A token the head output does hold but cannot burn, for instance one under a foreign
policy, leaves nowhere for that value to go. Intermediate steps are unaffected here,
since they never mint or burn and simply leave it in the continuing head output. A
participant can recover everything down to the last transaction by selecting their
own UTxOs, but that final transaction cannot be posted and the residual head output
stays stuck.

:::
