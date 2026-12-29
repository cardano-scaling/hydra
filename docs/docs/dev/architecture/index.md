# Architecture

This document describes the architecture of the current implementation
of a `hydra-node`. The following diagram represents the main
components of a Hydra node using the [C4 Component
Diagram](https://c4model.com/#ComponentDiagram) notation.

```mdx-code-block
import ArchitectureSvg from './hydra-components.svg';

<ArchitectureSvg className="architecture" />
```

:::info

This diagram is manually produced using the [PlantUML](https://plantuml.com) graphing tool with [C4 extensions](https://github.com/plantuml-stdlib/C4-PlantUML).

```
$ plantuml -tsvg architecture-c4.puml
```

:::

### Event sourcing

The `hydra-node` is an event sourced application. This means that the main logic is processing _inputs_ (also called commands) and produces _events_. These events are saved and loaded to persist application state across restarts. Also, most events are transformed to _outputs_ and can be observed on the API. See [Event Sourcing](./event-sourcing.md) for details.

### Network

The _network_ component is responsible for communication between Hydra nodes related to the off-chain part of the Hydra protocol. See [Networking](./networking.md) for details.

### Chain interaction

#### Chain

The chain component observes Cardano blocks and submits transactions that
advance the head. Its backend can connect to a local `cardano-node` socket or
use Blockfrost. Transaction construction and observation live in `hydra-tx`;
the node coordinates chain access and its fuel wallet. See
[chain configuration](../../configuration.md).

Hydra uses Conway ledger rules inside each head. When querying a local
Cardano node, the client reads the era and the requested protocol parameters
or UTxO at the same chain point.
It keeps Conway and Dijkstra results in their original era. Operations that
require Conway reject Dijkstra results.

The transaction library can build and observe Head lifecycle transactions in
either era. Observation reads the transaction and its input UTxO in the same
L1 era. Payouts keep their L1 transaction ID and output index. If a payout
contains a reference script that Conway cannot represent, the observer
rejects the entire payout instead of dropping the script.

The Direct backend follows Conway and Dijkstra blocks. On startup and
rollback it reads the fuel wallet balance and chain point together. The
wallet and persisted chain state keep only outputs that Conway can represent.
If a required Head or deposit output cannot be stored, Direct logs
`UnsupportedObservationOutput` and skips the observation. Unsupported change
does not prevent observation.

The standalone chain observer follows both eras over a local socket or
Blockfrost. It keeps the observed UTxO in the current L1 era. Both Blockfrost
followers use the protocol version from each block's epoch to decode its
transactions, since the same bytes can be valid in both eras.

Direct prepares, balances and signs L1 transactions using the active era and
its protocol parameters. It checks both again before submission. If either
has changed, or if `cardano-node` rejects the transaction because the era
changed, Direct refreshes the chain state and rebuilds once. An accepted
transaction or a lost response requires reconciliation before any retry.

The HTTP API still uses Conway transaction encoding. Direct forwards a
user-signed transaction on Dijkstra only if the transaction body, witnesses,
metadata and transaction ID are preserved. It never rebuilds a user-signed
transaction. If the era or parameters change while drafting a deposit, the
client must request a fresh draft. Before signing a Dijkstra deposit, Direct
checks that the API draft preserves all required signers and reconstructs
the balanced transaction. If a rejected L1 transaction cannot be encoded in
Conway, `FailedToPostL1Tx` reports its L1 transaction ID and the reason for
rejection. Blockfrost submission still uses Conway.

#### Wallet

The Hydra node maintains an internal wallet using the Cardano signing key provided to the `hydra-node`. This wallet is used to handle the payment of transaction fees and to sign transactions.

### Head logic

This component is at the core of the Hydra node, implementing the protocol's _state machine_. It is structured around the concepts of `Input`s and `Effect`s. `Input`s from the outside world are interpreted against the current state, potentially resulting in internal `Event`s, which are aggregated into an updated state. This can then produce `Effect`s, leading to 'side effects' on the outside world. The state available to the _head logic_ consists of the head's content (eg, current ledger, pending transactions) _and_ the data from layer 1 needed to observe and trigger on-chain transitions.

Input admission, network requests, client decommit, and chain settlement expose
a `workflow` with a named `Args` record. Callers assemble these inputs and use
`Workflow.run` to obtain the rule's `Program`. Argument fields remain lazy, and
each workflow retains its own topology. Diagram edge labels describe operations
without affecting execution. Network dispatch selects the deposit
view explicitly: `ReqSn` keeps all pending deposits for the head; the other
network workflows exclude the deposit claimed by the retained finalized commit.
`ReqDec` distinguishes the incoming transaction from any pending decommit;
its failure events identify the incoming transaction.
Decrement finalization events preserve the observed L1 output references; snapshot
verification and the local ledger continue to use the signed snapshot contents.

Rules import `Program` primitives explicitly and call them without qualification.
`traceB` (trace Boolean) labels a condition for diagnostic traces and returns its
value unchanged; the caller determines whether to continue, wait, or reject.
State destructuring uses `RecordWildCards`, with aliases where request and state
fields overlap. Complex `case` subjects use named, lazy intermediate results.

`ReqSn` constructs the snapshot from the applied UTxO, resolved commit/decommit
sets, and ordered transactions. The snapshot number and deposit ID come from
the request; the version is checked against the current coordinated state.

When `AckSn` confirms a snapshot, increment and decrement effects use the open
head's identity and parameters together with the verified snapshot and signatures.
Any chained snapshot request uses the coordinated state after confirmation.

The [Head logic machines](./head-logic-machines.md) page renders the Crem topologies and compositions directly from the source during each documentation build.

### Hydra smart contracts

This component represents all the Hydra smart contracts needed for the Hydra Head protocol operation. The head, minting, and CRS contracts use PlutusTx; the deposit validator uses Aiken. The implementation uses a KZG accumulator for UTxO commitments and fanout proofs, with native support in `rust-accumulator`.

Head transaction construction uses `Cardano.Api.Experimental.Tx`. These transactions are incomplete until the wallet adds fees, collateral, execution budgets and the script integrity hash using the current protocol parameters. The partial builder discards the provisional integrity hash required by the Experimental constructor. Supplemental output datums are retained in the witness set separately from ledger outputs. Signing and script evaluation use the Experimental API while the public transaction encoding remains the Cardano ledger encoding.

The native PlutusTx build targets UPLC 1.1.0 with sums-of-products encoding. The compiler is pinned to 1.72, which fixes unsupported builtin-data casing emitted by 1.71 at this target; the Plutus libraries remain at 1.71 for cardano-api compatibility. Compiler upgrades require execution tests against Conway, since the UPLC version alone does not guarantee ledger support for every emitted operation.

### Partial fanout

A head with many outputs can be fanned out across several transactions, each distributing a chosen subset, using a KZG accumulator commitment and membership proofs. See [Partial fanout](./partial-fanout.md) for details.

### API

The node exposes HTTP endpoints and a WebSocket event stream. Clients can
use JSON or negotiate CBOR. WebSocket history is opt-in; `Greetings` marks the
end of replay when requested. HTTP submission endpoints wait for a result or
return a pending response. See [API behavior](../../api-behavior.md).

### Persistence

The `hydra-node` state is persisted in a SQLite database file named `hydra.db`, located in the persistence directory specified by `--persistence-dir`. The persistence layer is responsible for loading historical messages and Hydra state from this database, as well as storing new events as they occur. Depending on the rotation configuration used at startup, old events may be compacted to improve restart times. The database schema is versioned using SQLite's `PRAGMA user_version` and migrations are applied automatically on startup. See [Event sourcing](./event-sourcing.md#sqlite-database) for details.

### Logging

The Hydra node logs all internal side effects as JSON-formatted messages to its _standard output_ stream.

### Monitoring

The Hydra node [optionally](../../getting-started.md#monitoring) exposes [Prometheus](https://prometheus.io/)-compliant _metrics_ through an HTTP server, on the standard `/metrics` endpoint.
