# Hydra Chain Observer

A lightweight executable designed to connect to a blockchain, such as the `hydra-node`, and streams chain observations as traces to `stdout`.

It supports two modes of operation: **Direct** connection to a node via socket, and connection through **Blockfrost** API.

In both modes, reporting observations to a [`hydra-explorer`](https://github.com/cardano-scaling/hydra-explorer) can be enabled.

The observer is **version-aware**: it detects which Hydra protocol version a transaction belongs to by matching head and deposit validator script hashes from an embedded registry covering all historical releases. A single observer instance can therefore serve all protocol versions on a given network.

Both modes observe Conway and Dijkstra transactions. When the chain moves
to Dijkstra, the observer upgrades the tracked Conway outputs and keeps
their original transaction IDs and indices. It stores Dijkstra outputs in
their native era. The JSON sent to the explorer stays the same.

## Direct Mode

The observer logs rollbacks. It keeps only the current UTxO and cannot
restore spent outputs or retract events already sent to the explorer.

To run the observer directly connected to a `cardano-node`, use the `--node-socket` option and specify the network id via `--mainnet` or `--testnet-magic`. Optionally, you can specify a starting point to observe using `--start-chain-from`:

``` shell
hydra-chain-observer \
  --node-socket testnets/preprod/node.socket \
  --testnet-magic 1 \
  --start-chain-from "41948777.5d34af0f42be9823ebd35c2d83d5d879c5615ac17f7158bb9aa4ef89072455a7"
```

## Blockfrost Mode

The observer uses `/epochs/{number}/parameters` to select the decoder for
each block. It caches the last epoch during replay. It checks each decoded
transaction ID against the hash from `/blocks/{hash}/txs/cbor`. If a response
contains fewer transactions than the block header reports, the observer
retries the block. An unknown future protocol version or invalid transaction
stops observation.

To run a chain observer using [blockfrost](blockfrost.io), use the `--blockfrost-project-path` option to point to a file containing your Blockfrost project API token (e.g. testnetA3C2E...). Optionally, you can specify a starting point to observe using `--start-chain-from`:

``` shell
hydra-chain-observer blockfrost \
  --blockfrost-project-path $PROJECT_TOKEN_PATH \
  --start-chain-from "41948777.5d34af0f42be9823ebd35c2d83d5d879c5615ac17f7158bb9aa4ef89072455a7"
```

## Report to hydra-explorer

Using the `--explorer` argument we can specify a hostname / port for a `hydra-explorer` instance to report observations to. For example using a `direct` observer:

``` shell
hydra-chain-observer \
  --node-socket testnets/preview/node.socket \
  --testnet-magic 2 \
  --start-chain-from "49533501.e364500a42220ea47314215679b7e42e9bbb81fa69d1366fe738d8aef900f7ee" \
  --explorer http://0.0.0.0:8080
```
