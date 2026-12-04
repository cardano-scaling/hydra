# Open a head on testnet

This tutorial demonstrates how to use `hydra-node` on Cardano's `preprod` testing environment to open a layer 2 state channel between two participants using the Hydra Head protocol. We'll also use [Mithril](https://mithril.network) for fast node bootstrapping.

This setup follows the [basic Hydra head](/topologies/basic) topology, establishing the 'green' Hydra head between `X` and `Y` as shown below:

![Two participants form a head; each runs a Hydra node connected to Cardano.](../../topologies/basic/basic-hydra-head.png)

## Prerequisites

- [ ] Terminal access to a machine which is reachable from the internet (forwarded ports)
- [ ] Either:
  - [ ] Another participant following this tutorial (recommended), or
  - [ ] Access to two such machines
- [ ] 100 test ADA per participant in a wallet on the `preprod` network.

## Step 0. Installation

This tutorial assumes the following tools are available on your system:

- [ ] Bash
- [ ] [Nix](https://nixos.org/download/) with flakes enabled
- [ ] `curl`
- [ ] `tar`
- [ ] [`jq`](https://jqlang.github.io/jq/)
- [ ] [`websocat`](https://github.com/vi/websocat).

Build Hydra from the pinned release and put its executables on your local
`bin/` path. This works on Linux and macOS and does not depend on release ZIP
attachments being available:

```shell
mkdir -p bin
hydra_version=2.5.0
nix build "github:cardano-scaling/hydra/${hydra_version}#hydra-node" --out-link hydra-node-build
nix build "github:cardano-scaling/hydra/${hydra_version}#hydra-tui" --out-link hydra-tui-build
ln -sfn "$PWD/hydra-node-build/bin/hydra-node" bin/hydra-node
ln -sfn "$PWD/hydra-tui-build/bin/hydra-tui" bin/hydra-tui
```

Then download Cardano node, Cardano CLI, and Mithril for your platform:

:::tip
Older versions of `jq` (`<= 1.6`) have a bug where they do not successfully
round-trip large integers, [which can cause
issues](https://github.com/cardano-scaling/hydra/issues/1679) you can verify
that you have a good version of jq with this command:

```
[[ $(jq -n '9223372036854775807') == "9223372036854775807" ]] \
  && echo "jq ok" \
  || echo "bad: please upgrade jq"
```

:::

<Tabs queryString="system">
<TabItem value="linux" label="Linux x86-64">

```shell
mkdir -p bin

cardano_node_version=11.2.1
curl --fail -L -O https://github.com/IntersectMBO/cardano-node/releases/download/${cardano_node_version}/cardano-node-${cardano_node_version}-linux-amd64.tar.gz
tar xf cardano-node-${cardano_node_version}-linux-amd64.tar.gz ./bin/cardano-node ./bin/cardano-cli
tar xf cardano-node-${cardano_node_version}-linux-amd64.tar.gz ./share/preprod --strip-components=3

curl --proto '=https' --tlsv1.2 -sSfL https://raw.githubusercontent.com/IntersectMBO/mithril/refs/heads/main/mithril-install.sh | sh -s -- -c mithril-client -d latest -p bin

chmod +x bin/cardano-node bin/cardano-cli bin/mithril-client
```

Finally, verify your node installation by running `./bin/hydra-node --help`

</TabItem>
<TabItem value="macos" label="Mac OS aarch64">

```shell
mkdir -p bin

cardano_node_version=11.2.1
curl --fail -L -O https://github.com/IntersectMBO/cardano-node/releases/download/${cardano_node_version}/cardano-node-${cardano_node_version}-macos-arm64.tar.gz
tar xf cardano-node-${cardano_node_version}-macos-arm64.tar.gz ./bin/cardano-node ./bin/cardano-cli './bin/*.dylib'
tar xf cardano-node-${cardano_node_version}-macos-arm64.tar.gz --strip-components=3 ./share/preprod/

curl --proto '=https' --tlsv1.2 -sSfL https://raw.githubusercontent.com/IntersectMBO/mithril/refs/heads/main/mithril-install.sh | sh -s -- -c mithril-client -d latest -p bin

chmod +x bin/cardano-node bin/cardano-cli bin/mithril-client
```

Finally, verify your node installation by running `./bin/hydra-node --help`

:::info
Recent versions of MacOS block unverified binaries to protect your system.

> *Apple cannot verify that "hydra-node" is free of malware that may harm your Mac or compromise your privacy.*

To proceed, you’ll need to allow it manually in the **Privacy & Security** section of your system settings.
:::

</TabItem>
</Tabs>

Next, set various environment variables to simplify command execution. Ensure each terminal you open to run these commands has these environment variables defined.

<Tabs queryString="system">
<TabItem value="linux" label="Linux x86-64">

```shell
export PATH="$PWD/bin:$PATH"
export GENESIS_VERIFICATION_KEY=$(curl --fail -sSL https://raw.githubusercontent.com/IntersectMBO/mithril/main/mithril-infra/configuration/release-preprod/genesis.vkey)
export ANCILLARY_VERIFICATION_KEY=$(curl --fail -sSL https://raw.githubusercontent.com/IntersectMBO/mithril/main/mithril-infra/configuration/release-preprod/ancillary.vkey)
export AGGREGATOR_ENDPOINT=https://aggregator.release-preprod.api.mithril.network/aggregator
export CARDANO_NODE_SOCKET_PATH="$PWD/node.socket"
export CARDANO_NODE_NETWORK_ID=1
```

</TabItem>
<TabItem value="macos" label="Mac OS aarch64">

```shell
export PATH="$PWD/bin:$PATH"
export GENESIS_VERIFICATION_KEY=$(curl --fail -sSL https://raw.githubusercontent.com/IntersectMBO/mithril/main/mithril-infra/configuration/release-preprod/genesis.vkey)
export ANCILLARY_VERIFICATION_KEY=$(curl --fail -sSL https://raw.githubusercontent.com/IntersectMBO/mithril/main/mithril-infra/configuration/release-preprod/ancillary.vkey)
export AGGREGATOR_ENDPOINT=https://aggregator.release-preprod.api.mithril.network/aggregator
export CARDANO_NODE_SOCKET_PATH="$PWD/node.socket"
export CARDANO_NODE_NETWORK_ID=1
export DYLD_FALLBACK_LIBRARY_PATH="$PWD/bin"
```

</TabItem>
</Tabs>

<details>
<summary>Other installation options</summary>

- Docker containers are published regularly
- Some projects provide system-level packages for installation and/or pre-built binaries for various platforms
- Building from source is always an option
- Some projects provide system-level packages for installation and/or pre-built binaries for various platforms
- Building from source is always an option.

Please check out each project's GitHub pages for more options.

</details>

## Step 1. Connect to Cardano

The Hydra Head protocol requires a connection to Cardano layer 1 to verify and post protocol transactions in a trustless way. Start by setting up a `cardano-node` on the public testnet. With Mithril, you can skip synchronizing the whole history and get started quickly.

Download the latest blockchain snapshot using `mithril-client` configured for the `preprod` network:

```shell
mithril-client --origin-tag HYDRA cardano-db download latest --backend v2 --include-ancillary
```

<details>
<summary>NixOS workaround</summary>

The dynamically linked `mithril-client` binary may not function out-of-the-box on NixOS.
You can workaround this by emulating a common Linux FHS environment:

```shell
alias mithril-client="steam-run mithril-client"
```

If you have a better solution or want to contribute static binaries to the
mithril CI, PRs are welcome!

</details>

Next, run a `cardano-node`:

```shell
cardano-node run \
  --config config.json \
  --topology topology.json \
  --socket-path ./node.socket \
  --database-path db
```

Once all the blocks have been replayed, you can monitor the synchronization
status using `cardano-cli` in a separate terminal window while the node
runs:

```shell
cardano-cli query tip
```

This should show something like:

```json
{
  "block": 1275938,
  "epoch": 88,
  "era": "Babbage",
  "hash": "7d22ae918f3ffd35e18c5a7859af27dbcbd29fe08f274b76c284c00042044a2e",
  "slot": 36501000,
  "slotInEpoch": 126600,
  "slotsToEpochEnd": 305400,
  "syncProgress": "100.00"
}
```

<details>
<summary>Bash auto-completion</summary>

Enhance your `bash` experience with auto-completion for `cardano-cli`:

```shell
source <(cardano-cli --bash-completion-script cardano-cli)
```

</details>

## Step 2. Prepare keys and funding

First, generate two Cardano key pairs and addresses for each participant on layer 1: a `-node` key that identifies the `hydra-node` on-chain and pays the fees for protocol transactions (the ada it holds is called **fuel**), and a `-funds` key holding the ada you commit into the head:

import Tabs from '@theme/Tabs';
import TabItem from '@theme/TabItem';

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
mkdir -p credentials

cardano-cli address key-gen \
  --verification-key-file credentials/alice-node.vk \
  --signing-key-file credentials/alice-node.sk

cardano-cli address build \
  --verification-key-file credentials/alice-node.vk \
  --out-file credentials/alice-node.addr

cardano-cli address key-gen \
  --verification-key-file credentials/alice-funds.vk \
  --signing-key-file credentials/alice-funds.sk

cardano-cli address build \
  --verification-key-file credentials/alice-funds.vk \
  --out-file credentials/alice-funds.addr
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
mkdir -p credentials

cardano-cli address key-gen \
  --verification-key-file credentials/bob-node.vk \
  --signing-key-file credentials/bob-node.sk

cardano-cli address build \
  --verification-key-file credentials/bob-node.vk \
  --out-file credentials/bob-node.addr

cardano-cli address key-gen \
  --verification-key-file credentials/bob-funds.vk \
  --signing-key-file credentials/bob-funds.sk

cardano-cli address build \
  --verification-key-file credentials/bob-funds.vk \
  --out-file credentials/bob-funds.addr
```

</TabItem>
</Tabs>

Next, fund these addresses. If you have test ada on the `preprod` network, distribute it to the newly created addresses:

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
echo "Send at least 30 tADA to alice-node:"
echo "$(cat credentials/alice-node.addr)"

echo "Send any amount of tADA or assets to alice-funds:"
echo "$(cat credentials/alice-funds.addr)"
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
echo "Send at least 30 tADA to bob-node:"
echo "$(cat credentials/bob-node.addr)"

echo "Send any amount of tADA or assets to bob-funds:"
echo "$(cat credentials/bob-funds.addr)"
```

</TabItem>
</Tabs>

:::info Where to get funds

In case you don't have test ada on `preprod`, you can use the [testnet faucet](https://docs.cardano.org/cardano-testnets/tools/faucet/) to fund your wallet or the addresses above. Note that due to rate limiting, it's better to request large sums for efficiency and distribute as needed.

If the combined 200 test ADA is at `alice-funds.addr`, this example sends 60 ADA to Bob's funds address and 30 ADA to each node wallet. Alice keeps the remaining change, less fees:

```
# Get alices UTxO state
cardano-cli query utxo \
    --address $(cat credentials/alice-funds.addr) \
    --out-file alice-funds-utxo.json

# Build a Tx to send funds from `alice-funds` to the others who need them: bob
# funds and nodes.
cardano-cli conway transaction build \
    $(cat alice-funds-utxo.json | jq -j 'to_entries[].key | "--tx-in ", ., " "') \
    --change-address $(cat credentials/alice-funds.addr) \
    --tx-out $(cat credentials/bob-funds.addr)+60000000 \
    --tx-out $(cat credentials/bob-node.addr)+30000000 \
    --tx-out $(cat credentials/alice-node.addr)+30000000 \
    --out-file tx.json

cardano-cli conway transaction sign \
  --tx-file tx.json \
  --signing-key-file credentials/alice-funds.sk \
  --out-file tx-signed.json

cardano-cli conway transaction submit --tx-file tx-signed.json
```

:::

You can check the balance of your addresses via:

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
echo "# UTxO of alice-node"
cardano-cli query utxo --address $(cat credentials/alice-node.addr) --out-file /dev/stdout | jq

echo "# UTxO of alice-funds"
cardano-cli query utxo --address $(cat credentials/alice-funds.addr) --out-file /dev/stdout | jq
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
echo "# UTxO of bob-node"
cardano-cli query utxo --address $(cat credentials/bob-node.addr) --out-file /dev/stdout | jq

echo "# UTxO of bob-funds"
cardano-cli query utxo --address $(cat credentials/bob-funds.addr) --out-file /dev/stdout | jq
```

</TabItem>
</Tabs>

Next, generate Hydra key pairs for use on layer 2. Use the

`hydra-tools` to generate the keys for `alice` and/or `bob` respectively:

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
hydra-node gen-hydra-key --output-file credentials/alice-hydra
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
hydra-node gen-hydra-key --output-file credentials/bob-hydra
```

</TabItem>
</Tabs>

If you are collaborating with another individual, exchange the verification (public) keys: `{alice,bob}-node.vk` and `{alice,bob}-hydra.vk` to ensure secure communication.

Before launching the `hydra-node`, it's crucial to establish and communicate each participant's network connectivity details. This includes the IP addresses and ports where `Alice` and `Bob's` nodes will be reachable for layer 2 network interactions. For this tutorial, we're using placeholder IP addresses and ports, which should be replaced with your actual network details:

<!-- TODO: can we make peers configurable via some text input? -->

Alice: <code>127.0.0.1:5001</code>

Bob: <code>127.0.0.1:5002</code>

The commands below use loopback addresses for two nodes on one machine. On
separate machines, replace each `--peer` with the other machine's reachable
address and add `--advertise HOST:PORT` using your own reachable address.
Keep API ports local; use an SSH tunnel for remote clients.

The next step involves configuring the protocol parameters for the ledger within our Hydra head. For the purposes of this tutorial, we'll modify the default Cardano layer 1 parameters to eliminate transaction fees, simplifying test interactions:

```
cardano-cli query protocol-parameters \
  | jq '.txFeeFixed = 0 |.txFeePerByte = 0 | .executionUnitPrices.priceMemory = 0 | .executionUnitPrices.priceSteps = 0 | .minFeeRefScriptCostPerByte = 0 | .maxTxSize = 10250' \
  > protocol-parameters.json
```

This removes L2 transaction fees while preserving the L1 minimum-ADA rule.
The reduced transaction-size limit leaves room for fanout overhead and is
intended for heads of up to 10 parties. See [ledger parameters](../configuration.md#ledger-parameters) before changing output-related limits. L1 operations still incur fees.

In summary, the Hydra head participants exchanged and agreed on:

- IP addresses and the port on which their `hydra-node` will run
- A Hydra verification key to identify them in the head
- A Cardano verification key to identify them on the blockchain
- Protocol parameters to use in the Hydra head.

## Step 3. Start the Hydra node

Scripts are pre-published for all [released](https://github.com/cardano-scaling/hydra/releases) `HYDRA_VERSION`s of the `hydra-node` and common Cardano networks. Consult the [user manual](../docs/configuration#reference-scripts) for guidance on publishing your own scripts.

Start the `hydra-node` using these parameters:

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
hydra-node \
  --node-id "alice-node" \
  --persistence-dir persistence-alice \
  --cardano-signing-key credentials/alice-node.sk \
  --hydra-signing-key credentials/alice-hydra.sk \
  --network preprod \
  --ledger-protocol-parameters protocol-parameters.json \
  --testnet-magic 1 \
  --node-socket node.socket \
  --api-port 4001 \
  --listen 0.0.0.0:5001 \
  --api-host 127.0.0.1 \
  --peer 127.0.0.1:5002 \
  --hydra-verification-key credentials/bob-hydra.vk \
  --cardano-verification-key credentials/bob-node.vk
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
hydra-node \
  --node-id "bob-node" \
  --persistence-dir persistence-bob \
  --cardano-signing-key credentials/bob-node.sk \
  --hydra-signing-key credentials/bob-hydra.sk \
  --network preprod \
  --ledger-protocol-parameters protocol-parameters.json \
  --testnet-magic 1 \
  --node-socket node.socket \
  --api-port 4002 \
  --listen 0.0.0.0:5002 \
  --api-host 127.0.0.1 \
  --peer 127.0.0.1:5001 \
  --hydra-verification-key credentials/alice-hydra.vk \
  --cardano-verification-key credentials/alice-node.vk
```

</TabItem>
</Tabs>

Verify that the node is operational by establishing a WebSocket connection to the API port:

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
websocat ws://127.0.0.1:4001 | jq
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
websocat ws://127.0.0.1:4002 | jq
```

</TabItem>
</Tabs>

The server sends `Greetings`, including the current `headStatus`, Head ID
when present, node version, and network status. Subsequent connectivity
changes arrive as events. Historical events are only replayed when the
connection requests `?history=yes`; see [API behavior](../api-behavior.md).

:::tip
You can use the `hydra-tui` to view the state of the node and perform actions
as well. For example, to run the TUI for Alice:

```
hydra-tui --connect 127.0.0.1:4001 \
  --funds-signing-key credentials/alice-funds.sk \
  --testnet-magic 1 --node-socket node.socket
```

:::

## Step 4. Open a Hydra head

Using the `jq` enhanced `websocat` session, we can now communicate with the `hydra-node` through its WebSocket API on the terminal. This is a duplex connection and we can just insert commands directly.

<!-- TODO: ideally we would have a ping-pong or hello command (eg, re-sending greetings) -->

Send this command to initialize a head through the WebSocket connection:

```json title="Websocket API"
{ "tag": "Init" }
```

The `Init` transaction is submitted on-chain and the head opens immediately with an empty UTXO set. You will see a `HeadIsOpen` message on your WebSocket connection confirming the head is now active.

## Step 5. Deposit funds into the head

The head is open but empty. To bring funds in, deposit UTXOs from layer 1 using the `POST /commit` HTTP endpoint of the `hydra-node`. Each party can deposit their own funds independently — deposits do not need to be coordinated or simultaneous.

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
cardano-cli query utxo \
  --address $(cat credentials/alice-funds.addr) \
  --out-file alice-deposit-utxo.json

curl --fail-with-body -sS http://127.0.0.1:4001/commit \
  -H 'Content-Type: application/json' \
  --data-binary @alice-deposit-utxo.json \
  > alice-deposit-tx.json

cardano-cli conway transaction sign \
  --tx-file alice-deposit-tx.json \
  --signing-key-file credentials/alice-funds.sk \
  --out-file alice-deposit-tx-signed.json

cardano-cli conway transaction submit --tx-file alice-deposit-tx-signed.json
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
cardano-cli query utxo \
  --address $(cat credentials/bob-funds.addr) \
  --out-file bob-deposit-utxo.json

curl --fail-with-body -sS http://127.0.0.1:4002/commit \
  -H 'Content-Type: application/json' \
  --data-binary @bob-deposit-utxo.json \
  > bob-deposit-tx.json

cardano-cli conway transaction sign \
  --tx-file bob-deposit-tx.json \
  --signing-key-file credentials/bob-funds.sk \
  --out-file bob-deposit-tx-signed.json

cardano-cli conway transaction submit --tx-file bob-deposit-tx-signed.json
```

</TabItem>
</Tabs>

The `hydra-node` drafts a balanced deposit transaction that you sign with your funds key and submit to layer 1. Observing the deposit produces `CommitRecorded`. It then matures, becomes active (`DepositActivated`), and is approved by all parties (`CommitApproved`). Only after the increment is observed does `CommitFinalized` confirm that the outputs are spendable on L2. With default activation settings, maturation takes roughly an hour plus the transaction-validity offset; see [deposit timing](../configuration.md#deposit-activation).

You can deposit at any time while the head is open — there is no need to wait for other parties or to coordinate deposits.

## Step 6. Use the Hydra head

In this step, we'll demonstrate a basic transaction between `alice` and `bob` using the Hydra head. Hydra reuses Cardano transaction formats and ledger validation, so tools such as `cardano-cli` can construct L2 transactions. Features tied to L1 consensus, staking, or governance are not provided by the head.

In this example, we will transfer 10 ada from Alice to Bob. Adjust the transaction amount based on the funds deposited into the head.

First, we need to select a UTXO to spend. We can query the current UTXO set directly from the API:

```shell
curl -s 127.0.0.1:4001/snapshot/utxo | jq
```

From the response, we would need to select a UTXO that is owned by `alice` to
spend:

<!-- TODO: make this for both parties -->

```shell
curl --fail-with-body -sS http://127.0.0.1:4001/snapshot/utxo \
  | jq --arg address "$(cat credentials/alice-funds.addr)" \
    'with_entries(select(.value.address == $address and (.value.value | keys) == ["lovelace"] and .value.value.lovelace >= 12000000))' \
  > utxo.json
TX_IN=$(jq -er 'keys[0] // error("Need an ADA-only UTxO of at least 12 ADA")' utxo.json)
```

Next, similar to the Cardano layer 1, build a transaction using the `cardano-cli` that spends this UTXO and sends it to an address. If you haven't done so already, obtain the address of your partner to send the funds to (in this case, `credentials/bob-funds.addr`, which `alice` would not have automatically).

```shell
LOVELACE=10000000
CHANGE=$(jq -er --arg input "$TX_IN" --argjson amount "$LOVELACE" \
  '.[$input].value.lovelace - $amount' utxo.json)
cardano-cli conway transaction build-raw \
  --tx-in "$TX_IN" \
  --tx-out "$(cat credentials/bob-funds.addr)+$LOVELACE" \
  --tx-out "$(cat credentials/alice-funds.addr)+$CHANGE" \
  --fee 0 \
  --out-file tx.json
```

Note that we need to use the `build-raw` version because the client cannot (yet?) index the Hydra head directly and would not find the UTxO to spend. This means we also need to create a change output with the correct amount. Additionally, since we have set the protocol parameters of the head to have zero fees, we can use the `--fee 0` option.

The filter selects an ADA-only input of at least 12 ADA, leaving at least
2 ADA of change after the 10 ADA payment.

Before submission, we need to sign the transaction to authorize spending `alice`'s funds:

```shell
cardano-cli conway transaction sign \
  --tx-body-file tx.json \
  --signing-key-file credentials/alice-funds.sk \
  --out-file tx-signed.json
```

Submit the transaction through the already open WebSocket connection. Generate the `NewTx` command for WebSocket submission:

```shell
cat tx-signed.json | jq -c '{tag: "NewTx", transaction: .}'
```

<details>
<summary>Alternative: use the HTTP API endpoint</summary>

Alternatively, you can submit the transaction using the HTTP API endpoint:

```shell
curl --fail-with-body -sS http://127.0.0.1:4001/transaction \
  -H 'Content-Type: application/json' \
  --data-binary @tx-signed.json
```

The HTTP endpoint provides a synchronous response with different status codes:
- **200 OK**: Transaction was included in a confirmed snapshot (includes `snapshotNumber`)
- **202 Accepted**: Transaction was accepted but not yet confirmed
- **400 Bad Request**: Transaction was rejected due to validation errors (includes `validationError`)
- **503 Service Unavailable**: The node cannot accept new work, for example while unsynchronized or its broadcast queue is stalled

</details>

The transaction will be validated by both `hydra-node`s and either result in a
`TxInvalid` message with a reason, or a `TxValid` message and a
`SnapshotConfirmed` with the new UTXO available in the head shortly after.

🎉 Congratulations, you just processed your first Cardano transaction off-chain
in a Hydra head!

## Step 7. Closing the Hydra head

Any participant can initiate closing the Hydra head. Use the WebSocket API to submit the closing command:

```json title="Websocket API"
{ "tag": "Close" }
```

The `hydra-node` will then submit a protocol transaction with the last known snapshot to the Cardano network. A smart contract on layer 1 will check the snapshot signatures and confirm the head is closed. The WebSocket API sends a `HeadIsClosed` message when this' Close' transaction is observed. Note that this can also happen if any other `hydra-node` closes the head.

:::caution Known bug
If the head does not close within approximately 30 seconds, you might need to submit the `Close` command multiple times.

See [#1039](https://github.com/cardano-scaling/hydra/issues/1039) for details.
:::

The message will include a `contestationDeadline`, set using the configurable `--contestation-period`. Until this deadline, the closing snapshot can be contested with a more recent, multi-signed snapshot. Your `hydra-node` will automatically contest for you if the closed snapshot is not the last known one.

We need to wait now until the deadline has passed, which will be notified by the
`hydra-node` through the WebSocket API with a `ReadyToFanout` message.

At this point, any head member can issue the distribution of funds on layer 1.
You can do this through the WebSocket API one last time:

```json title="Websocket API"
{ "tag": "Fanout" }
```

The node submits one or more transactions to L1. Intermediate steps produce
`HeadPartiallyFannedOut`. Completion produces `HeadIsFinalized`, whose
`finalizedUTxO` map contains the distributed outputs.

:::tip Selective fanout

Instead of automatically distributing the whole head, you can choose exactly which UTxOs to
distribute and in which order, paying the on-chain cost only for what you care about:

```json title="Websocket API"
{ "tag": "PartialFanout", "utxoToFanout": { /* a subset of the head's UTxO */ } }
```

Each `PartialFanout` distributes the selected subset (chunked across transactions
automatically if it is too large for one) and reports intermediate progress with a `HeadPartiallyFannedOut`
message containing the `distributedUTxO` and the `remainingUTxO`. Keep issuing
`PartialFanout` — selecting the entire remaining set when you want to finish — until the
head is drained, at which point the node automatically submits the final transaction that
burns the head tokens and emits `HeadIsFinalized`.

Note that selective fanout is sticky: once you send the first `PartialFanout`, the plain
`Fanout` command is no longer accepted for that head — you continue with `PartialFanout`
commands until the head is empty.

:::

To confirm, you can query the funds of both `alice` and `bob` on layer 1:

```shell
echo "# UTxO of alice"
cardano-cli query utxo --address $(cat credentials/alice-funds.addr) --out-file /dev/stdout | jq

echo "# UTxO of bob"
cardano-cli query utxo --address $(cat credentials/bob-funds.addr) --out-file /dev/stdout | jq
```

That's it. That's the full life cycle of a Hydra head.

## Bonus. Be a good citizen

As we have taken our funds from the testnet faucet and we do not need them
anymore, we can return all the remaining test ada of `alice` and `bob` back to the
faucet (before we throw away the keys):

<Tabs queryString="role">
<TabItem value="alice" label="Alice">

```shell
cardano-cli query utxo \
  --address $(cat credentials/alice-node.addr) \
  --address $(cat credentials/alice-funds.addr) \
  --out-file alice-return-utxo.json

cardano-cli conway transaction build \
  $(cat alice-return-utxo.json | jq -j 'to_entries[].key | "--tx-in ", ., " "') \
  --change-address addr_test1qqr585tvlc7ylnqvz8pyqwauzrdu0mxag3m7q56grgmgu7sxu2hyfhlkwuxupa9d5085eunq2qywy7hvmvej456flknswgndm3 \
  --out-file alice-return-tx.json

cardano-cli conway transaction sign \
  --tx-file alice-return-tx.json \
  --signing-key-file credentials/alice-node.sk \
  --signing-key-file credentials/alice-funds.sk \
  --out-file alice-return-tx-signed.json

cardano-cli conway transaction submit --tx-file alice-return-tx-signed.json
```

</TabItem>
<TabItem value="bob" label="Bob">

```shell
cardano-cli query utxo \
  --address $(cat credentials/bob-node.addr) \
  --address $(cat credentials/bob-funds.addr) \
  --out-file bob-return-utxo.json

cardano-cli conway transaction build \
  $(cat bob-return-utxo.json | jq -j 'to_entries[].key | "--tx-in ", ., " "') \
  --change-address addr_test1qqr585tvlc7ylnqvz8pyqwauzrdu0mxag3m7q56grgmgu7sxu2hyfhlkwuxupa9d5085eunq2qywy7hvmvej456flknswgndm3 \
  --out-file bob-return-tx.json

cardano-cli conway transaction sign \
  --tx-file bob-return-tx.json \
  --signing-key-file credentials/bob-node.sk \
  --signing-key-file credentials/bob-funds.sk \
  --out-file bob-return-tx-signed.json

cardano-cli conway transaction submit --tx-file bob-return-tx-signed.json
```

</TabItem>
</Tabs>
