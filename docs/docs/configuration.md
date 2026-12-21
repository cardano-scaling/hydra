# Configuration

```mdx-code-block
import TerminalWindow from '@site/src/components/TerminalWindow';
```

Running a Hydra head involves operating a Hydra node connected to other Hydra nodes and a Cardano node. The entire configuration of the `hydra-node` is managed through command-line options. Use the `--help` option to see a full list of available commands:

```shell
hydra-node --help
```

Below, we document selected aspects of the configuration. For a comprehensive guide, refer to the [tutorial](./tutorial) or specific _how to_ articles.

### YAML configuration file

Instead of passing every option as a CLI flag, you can write a YAML file and point `hydra-node` at it with `--config`:

```shell
hydra-node --config alice.yaml
```

Key names are the same as their CLI counterparts (kebab-case). Any CLI flag you also provide on the command line **overrides** the value from the file, so you can keep a shared base config and tweak individual options per-run.

A few things to keep in mind:

- **Relative paths are resolved relative to the config file's directory**, not the current working directory. For example, if `alice.yaml` lives in `/etc/hydra/` and sets `hydra-signing-key: alice.sk`, the node will look for `/etc/hydra/alice.sk` regardless of where you run `hydra-node` from.
- **Scalar fields**: CLI flags override YAML values. There is one known limitation: if you pass a CLI flag whose value happens to equal the compiled-in default (e.g. `--api-port 4001` when 4001 is the default), the YAML value wins silently. The node logs a warning when this happens, so watch for it on startup.
- **List fields** (`peers`, `hydra-verification-keys`, `cardano-verification-keys`): CLI and YAML values are **unioned**, not overridden. There is no way to "clear" the YAML list from the CLI — if you need full CLI control over a list, omit it from the config file.
- **Chain backend**: the node uses the backend from `chain.backend` in the file unless the command line passes a backend flag (`--node-socket`, `--testnet-magic`, `--mainnet`, `--blockfrost` or `--blockfrost-url`), even one whose value equals the default. A flag for the other backend replaces the file's backend, and that backend's other options take their defaults. A flag for the same backend replaces only its own value.

#### User policy file

Specify a policy file with `--policy`:

```shell
hydra-node --policy policies/head.yaml
```

The equivalent node configuration entry is `policy: policies/head.yaml`.
The CLI option takes precedence over the YAML entry. Relative paths supplied
on the command line are relative to the working directory; paths in the node
configuration are relative to that configuration file's directory.

The policy file uses YAML with settings under a top-level `head-policy` object.
The option is unset by default, and the configured path is included in `GET /config`.
The node reads the file once at startup and rejects unreadable or invalid files.
Restart the node to load a changed file.

For example, this policy permits ADA-only outputs, forbids L2 minting and burning,
and limits the Head to 100 spendable outputs:

```yaml
head-policy:
  allowed-assets: []
  l2-minting: forbidden
  max-utxo-count: 100
  max-output-value-assets: 0
  max-datum-bytes: 256
  allowed-script-addresses: []
```

Omitted fields impose no restriction. An empty `allowed-assets` list permits only
ADA; otherwise it lists allowed policy IDs, including every asset name under each
policy. `l2-minting: forbidden` applies to both ordinary transactions and decommits.
`deposits` accepts a list of allowed deposit transaction IDs: `[]` rejects new
deposits, while `null` or an omitted field permits all IDs. Rejected deposits remain
tracked and recoverable.

Use `deposit-signers` when you know the payment keys before Init but build
the deposit later. List their 56-character hexadecimal key hashes.

```yaml
head-policy:
  deposit-signers: ["0123456789abcdef0123456789abcdef0123456789abcdef01234567"]
```

At least one listed key must sign the deposit. Nodes check actual Shelley key
witnesses. Other signatures are allowed. Listing Hydra's fuel key authorizes
every deposit it signs. As with `deposits`, `[]` denies all new deposits and
`null` disables the rule. If both lists are set, both checks must pass.

Quote IDs in `deposits` and `allowed-assets` and hashes in `deposit-signers`. YAML can
interpret an unquoted ID containing only digits as a number, causing the node to
reject the policy at startup.

```yaml
head-policy:
  deposits:
    - "0123456789012345678901234567890123456789012345678901234567890123"
```

`max-output-value-assets` limits distinct non-ADA assets across the complete Head
UTxO, counting each policy ID and asset name once. The complete UTxO includes active
outputs, the incoming deposit selected for the snapshot, and outgoing decommit
outputs awaiting settlement. Outgoing outputs are excluded from `max-utxo-count`
but remain subject to asset, datum and script-address rules. Other pending deposits
do not count until selected.

`max-datum-bytes` limits serialized inline or supplemental datum bytes per output;
a datum hash has no datum bytes to check. `allowed-script-addresses` restricts script
payment addresses and leaves key addresses unrestricted. These optional rules do
not replace the ledger's checks or the hard accumulator capacity limit.

Policy validation is optional. Without `--policy`, a node runs ordinary ledger
validation without additional policy rules or a policy cache. The `configuredPolicy`
field in the API's `Greetings` environment identifies a loaded policy by its
fingerprint.

Before admitting `Init`, nodes check fresh signed configuration announcements from
every participant. All participants must either have no policy or configure the
same policy. If one participant enables a policy, every participant must configure
the same policy; a node without a policy also rejects Init in a mixed setup.
This configuration check does not enable policy validation on nodes without a policy.

Nodes watch for changes in etcd and reply as soon as they receive a new request.
Earlier agreement cannot authorize a new request. The check finishes as soon as
everyone agrees or a participant reports a mismatch. A mismatch or a missing
reply after 2 seconds produces `InitRejectedByPolicy`,
including the participants and policy fingerprints involved. No rejected Init is
retained or retried automatically. Correct the policy, restart the affected node,
and send Init again. Policy files are loaded at startup.

This check gates local Init submission only. Startup, chain processing and other
API connections remain available. The requesting WebSocket connection processes
its next command after the bounded check finishes. Closing, contesting, fanning
out and recovering funds do not require policy agreement. An Init submitted by
an older or external node is still observed; agreement is not enforced by the
on-chain validator, and declarations cannot prevent a peer from changing
configuration after acknowledging.

Configured-policy announcements retain their existing encoding and `policy/`
namespace. Older policy-enabled peers may acknowledge too slowly for the 2-second
check. Older nodes without a policy do not announce their configuration, so they
cannot satisfy this check or enforce the mixed-configuration rule themselves.

Nodes check the complete snapshot against their configured policy before proposing
or signing it, including ordinary transactions, deposits and decommits. A deposit
already authorised by a confirmed snapshot continues through settlement even when
new deposit admission is restricted. If the leader rejects a proposed snapshot,
it emits `SnapshotRequestRejectedByPolicy` with the policy violation.

When snapshot selection skips a deposit because of policy, the proposing node
emits `DepositRejectedByPolicy` through the live API and records it in its log.
The message includes `headId`, `rejectedDepositTxId`, `snapshotNumber` and the structured
`policyViolation`. The deposit remains pending and recoverable; a changing Head
UTxO can make it eligible later. Consecutive attempts with the same deposit, snapshot
number and reason produce one notification per running node. A new reason or
snapshot number is reported again. Notifications are not replayed after restart.

A new deposit must also satisfy policy at every intermediate transaction state.
If it does not, the node tries another deposit or proposes the ordinary
transactions without a deposit. After accepting a snapshot, the node removes
pending transactions that no longer satisfy policy from its local proposal queue
and emits `TxPrunedByPolicy` for each one. Their payloads remain available to
resolve later snapshot requests.

Transactions submitted before their inputs arrive are broadcast after checking
transaction-only policy rules. The node checks their resulting UTxO through the
normal transaction retry path, once their dependencies are available.

A Head opened with a policy records its fingerprint. Restarting that Head requires
the same policy until fanout completes, including while it is closed or partially
fanned out. Completion clears the binding while retaining the finalized Head's
identity. Earlier persisted state without a binding loads as unbound; restarting
it with a policy does not create a binding retroactively.

The node retains an in-memory policy summary between transactions. It updates the
summary for accepted local transactions and rebuilds it after snapshots, settlement
or state replacement. This cache is derived from the ledger state, is not persisted,
and does not replace ledger validation. No cache is built without a policy.

When a submitted transaction violates a configured policy, `POST /transaction`
returns HTTP 400 with a `SubmitTxPolicyInvalid` response containing the structured
`policyViolation`. Ledger failures retain the `SubmitTxInvalid` response.

#### Peer list with co-located keys

The YAML format lets you list each peer's addresses and verification keys together in one block. You can include your own node in the list — the node drops any entry whose address matches its own `listen`/`advertise` address, so a single peer block can be shared across all participants.

**Address matching for self-filtering:**

- If `advertise` is set, the self entry must match it exactly (same host string, same port).
- If only `listen` is set, a peer on the same port is considered self when:
  - `listen` is a wildcard (`0.0.0.0`, `::`, `*`) — any peer host on that port is self; or
  - both sides are loopback (`127.0.0.1`, `localhost`, `::1`) in some combination; or
  - the host strings match exactly.

If your `listen` uses a DNS name and your peers are written as IP addresses (or vice versa), self-filtering will *not* match — pin the form in both places, or set `advertise` explicitly.

**`alice.yaml`**
```yaml
node-id: "1"
listen: "127.0.0.1:5001"
advertise: "127.0.0.1:5001"
api-port: 4001
monitoring-host: "127.0.0.1"
monitoring-port: 6001
hydra-signing-key: "alice.sk"
peers:
  - address: "127.0.0.1:5001"          # self — filtered out automatically
    hydra-verification-key: "alice.vk"
    cardano-verification-key: "alice.cardano.vk"
  - address: "127.0.0.1:5002"
    hydra-verification-key: "bob.vk"
    cardano-verification-key: "bob.cardano.vk"
  - address: "127.0.0.1:5003"
    hydra-verification-key: "carol.vk"
    cardano-verification-key: "carol.cardano.vk"
ledger-protocol-parameters: "protocol-parameters.json"
persistence-dir: "persistence/alice"
chain:
  mode: cardano
  network: preview
  cardano-signing-key: "alice.cardano.sk"
  contestation-period: 43200
  deposit-period: 3600
  deposit-activation: 3600
  backend:
    mode: direct
    testnet-magic: 2
    node-socket: "node.socket"
```

The self entry (`127.0.0.1:5001` here) carries keys like every other peer — those keys are simply ignored for the self entry, which lets you copy the same `peers:` block into `bob.yaml` and `carol.yaml` and only change the top-level fields.

`bob.yaml` and `carol.yaml` follow the same structure — change `node-id`, `listen`/`advertise`, `api-port`, `monitoring-host`/`monitoring-port`, `hydra-signing-key`, `persistence-dir`, and `cardano-signing-key`.

#### Mirror nodes

A **mirror node** runs another instance of an existing party using the same signing keys. It adds an etcd peer, not another Hydra party. Add its address to the other nodes' peer lists **without** repeating that party's verification keys:

```yaml
# in alice.yaml, bob.yaml, carol.yaml
peers:
  - address: "127.0.0.1:5001"
    hydra-verification-key: "alice.vk"
    cardano-verification-key: "alice.cardano.vk"
  - address: "127.0.0.1:5002"
    hydra-verification-key: "bob.vk"
    cardano-verification-key: "bob.cardano.vk"
  - address: "127.0.0.1:5003"
    hydra-verification-key: "carol.vk"
    cardano-verification-key: "carol.cardano.vk"
  - address: "127.0.0.1:5004"   # mirror — address only, no keys
```

The mirror node itself lists all signing peers and includes its own address with full keys (so it knows which entries to filter out):

**`alice-mirror.yaml`**
```yaml
node-id: "1-mirror"
listen: "127.0.0.1:5004"
advertise: "127.0.0.1:5004"
api-port: 4004
monitoring-host: "127.0.0.1"
monitoring-port: 6004
hydra-signing-key: "alice.sk"          # same Hydra key as the primary alice node
peers:
  - address: "127.0.0.1:5001"          # alice primary — address only, no keys needed
  - address: "127.0.0.1:5002"
    hydra-verification-key: "bob.vk"
    cardano-verification-key: "bob.cardano.vk"
  - address: "127.0.0.1:5003"
    hydra-verification-key: "carol.vk"
    cardano-verification-key: "carol.cardano.vk"
  - address: "127.0.0.1:5004"          # self — filtered out automatically
    hydra-verification-key: "alice.vk"
    cardano-verification-key: "alice.cardano.vk"
ledger-protocol-parameters: "protocol-parameters.json"
persistence-dir: "persistence/alice-mirror"
chain:
  mode: cardano
  network: preview
  cardano-signing-key: "alice.cardano.sk"
  contestation-period: 43200
  deposit-period: 3600
  deposit-activation: 3600
  backend:
    mode: direct
    testnet-magic: 2
    node-socket: "node.socket"
```

Run each node in a separate terminal:

```shell
hydra-node --config alice.yaml
hydra-node --config alice-mirror.yaml
```

Gotchas when running mirror nodes:

- A **peer entry with exactly one verification key** (just `hydra-verification-key` or just `cardano-verification-key`) is rejected at startup. Signing peers need both; observer/mirror peers need neither.
- The mirror in this example reuses the primary Alice node's `hydra-signing-key`, so both processes sign as the same party. Hydra dedups identical `AckSn` messages (there is explicit handling for "same keys, multiple instances"), so this is safe while the two are in sync. The risks are at the edges: if one drifts out of sync and then resyncs, the process whose `AckSn` lost the race can end up one step behind the confirmed chain snapshot, and any on-chain action (close, contest) posted by both races on the UTxO. Treat the mirror as a warm standby rather than a second independent signer.
- Self-filtering compares host strings, so the `listen`/`advertise` value and the self peer entry must use the same form (both IP, or both DNS name). See the address-matching rules above.

### Cardano keys

In a Hydra head, each participant is authenticated using two sets of keys. The first set identifies a participant on the Cardano layer 1 and is used to hold ada for paying fees — the ada held by this key is what we call **fuel** (see [Fuel vs funds](#fuel-vs-funds)). Each `hydra-node` requires a `--cardano-signing-key`, and you must provide the `--cardano-verification-key` for each participant.

Generate a Cardano key pair using the `cardano-cli`:

```shell
cardano-cli address key-gen \
  --verification-key-file cardano.vk \
  --signing-key-file cardano.sk
```

:::tip HD wallet keys supported
The `hydra-node` also accepts **extended keys** (`PaymentExtendedSigningKeyShelley_ed25519_bip32` / `PaymentExtendedVerificationKeyShelley_ed25519_bip32`) as produced by HD wallets (e.g., Daedalus, hardware wallets). Extended keys are natively supported, so no manual conversion is needed.
:::

These keys authenticate on-chain transactions and ensure that only authorized participants can control the head's lifecycle, preventing unauthorized actors from interfering (eg, posting a spurious `Close`). While this issue does not put participants' funds at risk, it is still inconvenient and can be avoided.

### Hydra keys

The second set of keys are Hydra keys, used for multi-signing snapshots within a head. Although these keys may eventually support an aggregated multi-signature scheme, they currently use the Ed25519 format.

Generate new Hydra keys using the `hydra-node`:

```
hydra-node gen-hydra-key --output-file my-key
```

This command creates two files: `my-key.sk` and `my-key.vk` containing Hydra keys suitable for use inside a head.

For demonstration purposes, we also provide demo key pairs (`alice.{vk,sk}`, `bob.{vk,sk}`, and `carol.{vk,sk}`) in our [demo folder](https://github.com/cardano-scaling/hydra/tree/master/demo). These demo keys should not be used in production.

### Contestation period

The contestation period (CP) is an important protocol parameter, defined in seconds:

```
hydra-node --contestation-period 43200s
```

The contestation period is used to set the **contestation deadline**. That is, after `Close`, all participants have at minimum `CP` to submit a `Contest` transaction. The `hydra-node` does that automatically if it sees a closed state not be the latest it knows.

:::important Consistent contestation period

Being a protocol parameter, all participants in a head must configure the same `--contestation-period` value. Otherwise, the `Init` transaction will be ignored, preventing any participant from stalling or causing a denial-of-service (DoS) attack by setting an unreasonably large contestation period.

:::

:::important Positive periods

A non-positive contestation period is rejected when the `hydra-node` starts, whether it comes from `--contestation-period` or from a configuration file. Note that `--contestation-period` rounds a fractional value up to the next whole second (`60.5s` becomes `61s`), while a configuration file accepts whole seconds only, so prefer whole seconds everywhere, since all participants must end up with the same value.

On-chain the field is unconstrained: the head minting policy checks neither its sign nor its precision, so an `Init` transaction can carry a zero, negative or fractional contestation period. A `hydra-node` and a `hydra-chain-observer` ignore any `Init` whose contestation period is not a positive whole number of seconds. Rejecting rather than rounding is deliberate: a rounded value would match a participant's configuration, so the head would be joined, and could then never be closed, because the closing transaction writes the rounded value back and the head validator requires it to equal what the opening datum held. The deposit period below is treated the same way, except that zero is allowed for it.

:::

The default contestation period is **12 hours (43200 seconds)**, aligned with Cardano's **safe zone** (~12 hours, derived from `3 * k / f`). This ensures that L1 transactions have enough time to settle and participants can reliably dispute when needed. On testnets, you can use shorter periods (e.g., `--contestation-period 600s`) to speed up testing.

:::danger Mainnet safety
On mainnet, the contestation period should be **at least 12 hours**. Shorter periods may not provide sufficient time for dispute resolution due to Cardano's consensus security parameters. See [#2389](https://github.com/cardano-scaling/hydra/issues/2389) for details.
:::

The contestation deadline decides when a closed head can be fanned out. At worst, this is `(1 + n) * CP` after submitting a `Close` transaction, where `n` is the number of participants in the head. This is because the deadline is pushed forward on each `Contest`. With no contestations which may still be `2 * CP` after `Close` depending on the upper validity set on che close transaction. The `hydra-node` currently picks a blanket 200 seconds as [max grace time](pathname:///haddocks/hydra-node/Hydra-Chain-Direct-Handlers.html#v:maxGraceTime).

:::warning Invalid `Close` and `Contest` transactions

Depending on the upper validity picked by `hydra-node` and the current network conditions, `Close` and `Contest` transactions could become invalid and be silently rejected by the `cardano-node` to which they have been submitted. This can happen, for example, if:
* The network is congested with many transactions waiting to be included in a block
* The node's connectivity to the network drops, and the transaction is not propagated to block producers fast enough.

Currently, the `hydra-node` does not handle this situation. Each client application should implement a retry mechanism based on the expected time for transaction inclusion.
:::

#### Node synchronization policy

In addition to governing on-chain disputes, the contestation period is also used to determine when a Hydra node is considered **in sync** with the Cardano chain.

:::important
By default, if a node has not observed a new block for **_half the contestation period_**, it is considered **out of sync** and transitions to a **catching up** state.
Beyond this period, the node will reject client inputs and refuse to process new transactions or sign snapshots. This ensures that nodes process inputs only when their view of the chain is recent enough to safely enforce L2 interactions on L1, preserving head safety.
:::

For example, if the head has already closed on L1 but the node is behind the chain by more than the contestation period, it is unsafe to continue signing snapshots on L2, because the node may be unable to contest the head closing and those L2 interactions will become invalid and lost.

In other words, _we can’t risk processing L2 actions while running out of time._

:::warning
A party must not go offline longer than the configured contestation period, otherwise it risks being unable to contest a head closing, violating the principle of head safety.
:::

Using T/2 gives a clean safety property:

  _"An in-sync Hydra node always has at least half the contestation period (T/2)
  to observe and react to an on-chain event."_

This margin:
  - allow for backend or network lag,
  - gives the node time to catch up,
  - ensures it will see at least one new block within the full contestation period (T).

> This policy is based on **wall-clock time**, not the latest known chain tip, as it is unreliable while the chain backend is still synchronizing with the Cardano network.

As a rule of thumb:

  * Large contestation ⇒ relaxed sync requirement:
    - Suitable when blocks may be observed every large period of time.
    - **Availability requirement is low:** the node may be offline for longer periods
      (up to half the contestation period) without falling out of sync.

  * Low contestation ⇒ strict sync requirement:
    - Suitable only for fast and reliable networks where blocks are seen frequently.
    - **Availability requirement is high:** the node must not be offline for more
      than half the contestation period to remain in sync.

:::info
The API server notifies clients whenever the node falls out of sync or returns to a synchronized state.
:::

#### Custom unsynced period

If the default behavior (half the contestation period) does not fit your use case, you can explicitly configure the unsynced period using the `--unsynced-period` option:

```
hydra-node --unsynced-period 3600s
```

This sets the period (in seconds) after which the node considers itself out of sync with the chain. For example, with `--unsynced-period 3600s`, if no new block is observed for 1 hour, the node will transition to the "catching up" state.

:::warning
The unsynced period should generally be shorter than the contestation period to ensure safety. Setting it too large may cause the node to continue processing L2 transactions when it can no longer safely enforce them on L1.
:::

If not provided, the unsynced period defaults to half the contestation period, maintaining the safety property that an in-sync node always has sufficient time to react to on-chain events.

With Blockfrost, the chain follower waits for a block to have at least one successor and polls at the network's average block interval once caught up. Block production gaps, polling and indexing delays contribute to the reported drift. A `60s` contestation period gives a default unsynced period of only `30s`, so even a node following the latest eligible block can reject `Init` with `RejectedInputBecauseUnsynced`. Use a longer contestation period for public testnets. Increasing only `--unsynced-period` reduces the time available to react during a contestation.

:::info
This option only applies when connected to a Cardano chain. In [offline mode](#offline-mode), there is no real chain to sync with, so the node is always considered in sync.
:::

### Deposit period

The deposit period (DP) is a **protocol parameter** that must be agreed upon by all participants before opening a head. It is embedded in the on-chain head state when the head is initialized, and each `hydra-node` validates that its configured `--deposit-period` matches the on-chain value when it observes an `Init` transaction. A node with a mismatching value will ignore the head entirely.

```
hydra-node --deposit-period 7200s
```

Anyone can submit a deposit transaction that targets a given head. Each deposit has a **deposit deadline**, after which a deposit can be recovered. All participants need to agree before a deposit can be incremented into the head state and deposited funds are made available on the L2.

For a deposit to be considered by the `hydra-node` the deadline must be further out than `now + DP`.

`--deposit-period` must be a non-negative whole number of milliseconds, the precision the on-chain datum records. `--deposit-activation` must be non-negative, at any precision. `0s` is allowed for both: it removes the period margin or the extra maturation delay after the transaction's upper validity bound, respectively. A negative duration is rejected at startup, as is a negative deposit period observed in a head's datum.

### Deposit activation

The deposit activation (DA) controls **only** how long a deposit must mature before it transitions from `Inactive` to `Active` and can be incremented into the head. It is independent from the deposit period and defaults to `3600s`.

For short tests, set `--deposit-activation 60s` explicitly on every participant. Reducing `--contestation-period` or `--deposit-period` does not shorten the default one-hour activation delay. A recorded deposit remains inactive until it matures; `DepositActivated` signals that it becomes eligible for inclusion.

```
hydra-node --deposit-activation 1800s
```

The `hydra-node` picks the deadline `now + DA + 2 * DP` for any deposit transactions created through `POST /commit`. The node measures maturity from the transaction's upper validity bound, which is later than drafting time. The lifecycle has three windows:

- **Maturity**: until the upper validity bound plus `DA`.
- **Active**: from maturity until `deadline - DP`.
- **Expiry margin**: the final `DP` before the deadline, when the node stops proposing the deposit but recovery is not yet allowed.

For example, with `--deposit-activation 1800s` and `--deposit-period 3600s`, a deposit becomes active roughly 30 minutes after drafting, plus the upper-validity offset. It remains eligible until 1.5 hours after drafting and can be recovered after 2.5 hours. These are eligibility windows; actual settlement also requires all parties to agree and an increment to land on L1.

Keeping the default `3600s` for both flags reproduces the previous behaviour where the deadline was `now + 3 * DP`. Like the deposit period, all nodes in a head should configure identical values.

See the [how-to](./how-to/incremental-commit) and [protocol documentation](./dev/protocol#incremental-commits) for more details.

### Reference scripts

The `hydra-node` uses reference scripts to reduce transaction sizes driving the head's lifecycle. Specify the `--hydra-scripts-tx-id` to reference the correct scripts. The `hydra-node` will verify the availability of these scripts on-chain.

:::important Alternative: use --network
Use `--network preview`, `--network preprod`, or `--network mainnet` to select the scripts published for your Hydra release. This selects script transaction IDs only. Also set the chain connection to the matching network: `--testnet-magic 2`, `--testnet-magic 1`, or `--mainnet`, respectively. In YAML, set `chain.backend.testnet-magic` or `chain.backend.mainnet`.
:::

:::warning
`--network` argument only works with officially released hydra-node versions!
:::

Check the scripts against which a hydra-node was compiled using:

```shell
hydra-node --hydra-script-catalogue
```

For public [(test) networks](https://book.world.dev.cardano.org/environments.html), we publish Hydra scripts with each new release, listing transaction IDs in the [release notes](https://github.com/cardano-scaling/hydra/releases) and [`networks.json`](https://github.com/cardano-scaling/hydra/blob/master/hydra-node/networks.json).

To publish scripts yourself, use the `publish-scripts` command:

```shell
hydra-node publish-scripts \
  --testnet-magic 42 \
  --node-socket /path/to/node.socket \
  --cardano-signing-key cardano.sk
```

This command outputs a transaction ID upon success. The provided key should hold sufficient funds (> 50 ada) to create multiple **UNSPENDABLE** UTXO entries on-chain, each carrying a script referenced by the Hydra node.

:::info
One of those entries is the `νCRS` output, which carries the common reference string used to verify the [membership proofs](./dev/architecture/partial-fanout.md) on every fanout transaction. A node pointed at scripts published before this output existed fails to start with a `MissingScript "νCRS"` error, so those scripts need to be re-published.
:::

```shell
hydra-node publish-scripts \
  --testnet-magic 42 \
  --node-socket /path/to/node.socket \
  --cardano-signing-key cardano.sk
```

You can also use blockfrost for script publishing. On top of providing cardano signing key you need to provide a path to the file containing the blockfrost [project id](https://blockfrost.dev/overview/getting-started#creating-first-project) and the base URL of the API, as described in [Through Blockfrost](#through-blockfrost).

```shell
hydra-node publish-scripts \
  --blockfrost /path/to/blockfrost-project.txt \
  --blockfrost-url https://cardano-preprod.blockfrost.io \
  --cardano-signing-key cardano.sk
```

### Ledger parameters

The ledger is at the core of a Hydra head. Hydra is currently integrated with Cardano and assumes a ledger configuration similar to layer 1. This translates as a command-line option `--ledger-protocol-parameters`. This defines the updatable protocol parameters such as fees or transaction sizes. These parameters follow the same format as the `cardano-cli query protocol-parameters` output.

We provide existing files in [hydra-cluster/config](https://github.com/cardano-scaling/hydra/blob/master/hydra-cluster/config), which can be used as the basis. They are a copy of the current mainnet parameters, with three deliberate changes:

* All fees are nullified (`txFeeFixed`, `txFeePerByte`, `executionUnitPrices`, `minFeeRefScriptCostPerByte`), so transactions inside a head cost nothing.
* `maxTxSize` is *lowered* to 10250 bytes. Every UTxO produced inside a head must eventually be distributed on layer 1 by a fanout transaction, which additionally carries roughly 5.8 kB of overhead (most of it the head's minting policy, which cannot be a reference script). A larger `maxTxSize` on layer 2 would allow creating a single output (for example one with a big inline datum or reference script) that no fanout transaction can ever fit under the layer 1 limit of 16384 bytes, permanently locking funds in the head. The value 10250 is safe for heads of up to 10 parties; each additional party costs about 31 bytes of fanout overhead.
* `utxoCostPerByte` is kept at the mainnet value. Lowering it would allow outputs below the layer 1 minimum ada requirement, which would make the fanout transaction invalid on layer 1.

While Hydra's ledger re-uses the same rules and code as layer 1 (isomorphic), only some parameters can be altered safely. Anything that applies strictly to transaction validation and never gets reflected in the UTxO is safe to relax: fees and execution unit prices can be zeroed, and `maxTxExecutionUnits` can be raised, since layer 2 scripts are never re-executed on layer 1. Anything that shapes what a single output can look like must remain at least as restrictive as on layer 1: do not raise `maxTxSize` or `maxValueSize`, and do not lower `utxoCostPerByte`, as any of these could make a head impossible to fan out.

:::info About protocol parameters
Many protocol parameters are irrelevant in the Hydra context (eg, there is no treasury or stake pools within a head). Therefore, parameters related to reward incentives or delegation rules are unused.
:::

### Fuel vs funds

Transactions driving the head lifecycle (`Init`, `Close`, etc) must be submitted to layer 1 and hence incur costs. The node uses the largest ada-only UTXO owned by its `--cardano-signing-key` to pay fees and serve as collateral. It also selects the `Init` seed from ada-only UTXOs. We refer to these outputs as **fuel**. Token-bearing outputs remain in the wallet but are not selected as fuel, because the node does not construct a collateral return.

Keep at least one ada-only UTXO with enough ada for the transaction and its change output. Without one, `Init` reports `NoSeedInput` and fee balancing reports `NoFuelUTXOFound`. `publish-scripts` spends the wallet's UTXOs and consolidates change, including any tokens. If you use the same wallet for publishing and running the node, send a separate ada-only output to it afterwards or use an ada-only wallet for publishing.

Consequently, sending some ada to the address of this 'internal wallet' is required. To get the address for the Cardano keys as generated above, one can use, for example, the `cardano-cli`:

```shell
cardano-cli address build --verification-key-file cardano.vk --mainnet
# addr1v92l229athdj05l20ggnqz24p4ltlj55e7n4xplt2mxw8tqsehqnt
```

The `hydra-tui` can display this fuel alongside the commit funds on the `Funds`
tab: pass the internal wallet's verification key via `--fuel-key cardano.vk`.
The fuel listing is display-only and is never used when committing.

While the `hydra-node` needs to pay fees for protocol transactions, any wallet can be used to deposit **funds** into an open Hydra head. The `hydra-node` provides an HTTP endpoint at `POST /commit`, allowing you to specify either:
 - A set of `UTXO` outputs to deposit (belonging to public keys), or
 - A _blueprint_ transaction along with the `UTXO` that resolves it.

This endpoint returns a deposit transaction, which is balanced, and all fees are paid by the `hydra-node`. The wallet must sign and submit this transaction to the Cardano network. See the [API documentation](pathname:///api-reference#operation-publish-/commit) for details.

For more details, refer to the [how to deposit funds](./how-to/incremental-commit) guide.

### Connect to Cardano

The `hydra-node` must be connected to the Cardano network, unless running in [offline mode](./configuration.md#offline-mode).

Hydra node can talk to cardano-node directly or it can be used with the [`Blockfrost API`](https://blockfrost.io/).

#### Through a cardano-node

When using a direct connection to a [`cardano-node`](https://github.com/input-output-hk/cardano-node/) please refer to existing documentation on starting a node, for example on [developers.cardano.org](https://developers.cardano.org/docs/get-started/cardano-node/running-cardano), or [use Mithril](https://mithril.network/doc/manual/getting-started/bootstrap-cardano-node) to bootstrap the local node.

To specify how to connect to the local `cardano-node`, use `--node-socket` and `--testnet-magic`:

```shell
hydra-node \
  --testnet-magic 42 \
  --node-socket devnet/node.socket
```

#### Through Blockfrost

If you decide to use `Blockfrost` service then hydra-node is started with provided path to the blockfrost [project file](https://blockfrost.dev/overview/getting-started#creating-first-project) and the base URL of the API, without the `/api/v0` suffix. For Blockfrost itself the URL is `https://cardano-<network>.blockfrost.io`, where `<network>` is `mainnet`, `preprod` or `preview`. The whole content of the project file is sent in the `project_id` header, so a Blockfrost project id, which starts with the network name, is used as it is. Underlying Cardano network is then determined by what the service serves so you should not specify `--mainnet` or `--testnet-magic` arguments:

```shell
hydra-node \
  --blockfrost blockfrost-project.txt \
  --blockfrost-url https://cardano-preprod.blockfrost.io
```

In a YAML configuration file, set `project-path` and `base-url` under `chain.backend` with `mode: blockfrost`. With `--config`, `--blockfrost` or `--blockfrost-url` on the command line replaces only that one value from the file. Without `--config`, `--blockfrost-url` alone uses the project file `blockfrost-project.txt`. The node fails at startup if neither the command line nor the configuration file gives a base URL.

To use another service that implements the Blockfrost API (a hosted endpoint, [Dolos](https://github.com/txpipe/dolos) or [Dingo](https://github.com/blinklabs-io/dingo)), give its base URL instead. The project file then contains the project id or API key the service expects:

```shell
hydra-node \
  --blockfrost blockfrost-project.txt \
  --blockfrost-url https://cardano-preprod.blockfrost-m1.dmtr.host
```

The service must answer the endpoints the Blockfrost chain backend uses, including `/blocks/{hash}/next`, `/blocks/{hash}/txs/cbor`, `/network/eras` and `/pools`.

:::info
The `hydra-node` is compatible with the Cardano `mainnet` network, and can consequently operate using **real funds**. Please be sure to read the [known issues](/docs/known-issues) to fully understand the limitations and consequences of running Hydra nodes on mainnet. To choose `mainnet`, use `--mainnet` instead of `--testnet-magic`.
:::

Using the direct node connection or Blockfrost, the `hydra-node` synchronizes the chain and observes Hydra protocol transactions. On startup, it starts observing from the chain's tip. Once a Hydra head has been observed, the point of the last known state change is used automatically.

You can manually set the intersection point using `--start-chain-from <slot>.<hash>` which specifies a `slot` and block header `hash`. For example:

```shell
hydra-node \
  --testnet-magic 2 \
  --node-socket preview/node.socket \
  --start-chain-from 49533501.e364500a42220ea47314215679b7e42e9bbb81fa69d1366fe738d8aef900f7ee
```

To synchronize from the genesis block, use `--start-chain-from 0`.

:::info
If the `hydra-node` already tracks a head in its `hydra.db` and `--start-chain-from` is given, the **newer** point is used.
:::

### Offline mode

Hydra supports an offline mode that allows for disabling the layer 1 interface – the underlying Cardano blockchain from which Hydra heads acquire funds and to which funds are eventually withdrawn. Disabling layer 1 interactions allows use cases that would otherwise require running and configuring an entire layer 1 private devnet. For example, the offline mode can be used to quickly validate a series of transactions against a UTXO, without having to spin up an entire layer 1 Cardano node.

As an offline head will not connect to any chain, we need to provide an `--offline-head-seed` manually, which is a hexadecimal byte string. Offline heads can still use the L2 network and to make multiple `hydra-node` "see" the same offline head, the offline head seed needs to match along with provided [hydra keys](#hydra-keys).

To initialize UTxO state available on the L2 ledger, offline mode takes an obligatory `--initial-utxo` parameter, which points to a JSON-encoded UTxO file. See the [API reference](pathname:///api-reference#schema-UTxO) for the schema.

For example, the following UTxO contains 100 ADA owned by test key [alice-funds.sk](https://github.com/cardano-scaling/hydra/tree/master/hydra-cluster/config/credentials/alice-funds.sk):
```json utxo.json
{
  "0000000000000000000000000000000000000000000000000000000000000000#0": {
    "address": "addr_test1vp5cxztpc6hep9ds7fjgmle3l225tk8ske3rmwr9adu0m6qchmx5z",
    "value": {
      "lovelace": 100000000
    }
  }
}
```

A single participant offline Hydra head can be started with our demo keys and protocol parameters:
```shell
hydra-node \
  --offline-head-seed 0001 \
  --initial-utxo utxo.json \
  --hydra-signing-key demo/alice.sk \
  --ledger-protocol-parameters hydra-cluster/config/protocol-parameters.json
```

Offline mode first opens an empty head, then simulates depositing the initial
UTxO. Wait for `CommitFinalized` before spending those outputs.

The simulated deposit for the initial UTxO has no key witnesses. Leave
`deposit-signers` unset in offline mode to allow that deposit.

As the node is not connected to a real network, genesis parameters that normally influence things like time-based transaction validation cannot be fetched and are set to defaults. To configure block times, set `--ledger-genesis` to a Shelley genesis file similar to the [shelley-genesis.json](https://book.world.dev.cardano.org/environments/mainnet/shelley-genesis.json).

### API server

The `hydra-node` exposes an [API](/api-reference) for clients to interact with the hydra node, submit transactions to an open, but also initialize / close Hydra heads!

As the API is not authenticated by default, the node is only binding to `localhost`/`127.0.0.1` interfaces and listens on port `4001`. This can be configured using `--api-host` and `--api-port`.

:::warning
The API is not authenticated, and if exposed, an open head can be easily closed through the API!
:::

The API server also supports `TLS` connections (`https://` and `wss://`) when a certificate and key are configured with `--tls-cert` and `--tls-key` respectively.

#### Inspecting the effective configuration

The node exposes a `GET /config` endpoint that returns the effective configuration as a JSON document — the result of merging the YAML config file with any CLI overrides, after resolving all relative paths to absolute ones.

```mdx-code-block
<TerminalWindow>
{`curl http://localhost:4001/config`}
</TerminalWindow>
```

The response mirrors the YAML config file format (kebab-case keys, same hierarchy):

```json
{
  "node-id": "1",
  "listen": "127.0.0.1:5001",
  "api-host": "127.0.0.1",
  "api-port": 4001,
  "monitoring-host": "127.0.0.1",
  "quiet": false,
  "hydra-signing-key": "/abs/path/to/alice.sk",
  "hydra-verification-keys": ["/abs/path/to/bob.vk"],
  "peers": ["127.0.0.1:5002"],
  "persistence-dir": "/abs/path/to/persistence/alice",
  "ledger-protocol-parameters": "/abs/path/to/protocol-parameters.json",
  "use-system-etcd": false,
  "api-transaction-timeout": 300.0,
  "chain": {
    "mode": "cardano",
    "cardano-signing-key": "/abs/path/to/alice.cardano.sk",
    "cardano-verification-keys": [],
    "contestation-period": 43200,
    "deposit-period": 3600.0,
    "deposit-activation": 3600.0,
    "unsynced-period": 21600.0,
    "backend": {
      "mode": "direct",
      "node-socket": "/abs/path/to/node.socket",
      "testnet-magic": 2
    }
  }
}
```

This is useful for verifying that all paths were resolved correctly, that CLI flags took effect, and for debugging configuration issues. The full schema is described in the [API reference](pathname:///api-reference#operation-subscribe-/config).

:::caution

The response exposes **absolute filesystem paths** to signing keys, sockets, and the persistence directory. The API is unauthenticated (see the warning above) — do not expose the API port to networks you do not trust.

:::

### Auto compaction of networking buffers

Since switching to the [`etcd`-backed network configuration](https://github.com/cardano-scaling/hydra/pull/1854), the system is more resiliant to nodes going offline.

By default, etcd compaction retains **1000 revisions**. A revision can contain a batch of Hydra messages, so this is not a fixed message count or offline duration.

You can override this by setting the relevant `etcd` [environment variables](https://etcd.io/docs/v3.6/op-guide/configuration/). For example, to configure retention of 7 days worth of network messages, in the call to running hydra-node, you can define:

```
export ETCD_AUTO_COMPACTION_MODE=periodic
export ETCD_AUTO_COMPACTION_RETENTION=168h
hydra-node --config alice.yaml
```

### Network protocol version and upgrades

Nodes of the same head must run the same network protocol version to exchange
messages. The wire format changed in protocol version 2 (messages are batched
into single etcd values), so a node running an older version silently drops
values written by a newer one. A mismatch is reported to API clients as a
`NetworkVersionMismatch` server output, but the node keeps running, so watch
for it after upgrades. Upgrade all members of a head together before resuming
operation; there is no support for mixed-version heads.

### Snapshot signing thread pool

Computing the snapshot accumulator commitment runs through a Rust library
(`rust-accumulator`) which parallelizes with a [rayon](https://github.com/rayon-rs/rayon)
thread pool sized to all visible cores by default. On hosts where hydra-node
shares cores with other latency-sensitive processes (such as cardano-node), the
pool size can be bounded via the environment:

```
export RAYON_NUM_THREADS=2
```

This trades some per-snapshot signing latency on large UTxO sets for less
scheduler interference; with small UTxO sets the effect is negligible.
