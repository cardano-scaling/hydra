---
sidebar_position: 3
---

# Submit a transaction

This section describes how to submit a transaction to an already open head using the `NewTx` command of the WebSocket API.

Payments can arrive out of order. If an input is missing, the node waits for it
and retries when it appears. Once a second, the node checks how many distinct
inputs payments are waiting for. After five seconds, it schedules a final
validation on the first check when that count has stayed the same. If the
count keeps changing, the node schedules the final check after 20 seconds.
Finding another missing input does not restart the wait. A payment that still
fails validation can produce `TxInvalid`. This also applies when another
payment spent the input.
Each node can hold up to 4,096 such payments. Further payments use the usual
short retries while this queue is full. As with other retries, restarting the
node clears this queue.

This example assumes zero L2 fees and an ADA-only input. Replace the sample
input reference, destination address, and signing-key path with your own.

First, query the UTxO available in the head:

```
curl --fail-with-body -sS http://127.0.0.1:4001/snapshot/utxo | jq
```

Below is an example response:

```json title="Example response of GET /snapshot/utxo"
{
  "8690d7618bb88825d6ec7cfbe2676779b8f4633cb137a1c12cd31b4c53f90f32#0": {
    "address": "addr_test1vrdhewmpp96gv6az4vymy80hlw9082sjz6rylt2srpntsdq6njxxu",
    "datum": null,
    "datumhash": null,
    "inlineDatum": null,
    "referenceScript": null,
    "value": {
      "lovelace": 100000000
    }
  }
}
```

Assuming the single UTXO is owned by `some-payment-key.sk` and you want to send all of it to another address, you can use `cardano-cli` (or your preferred transaction builder) to construct and sign a transaction:

```shell title="Transaction building"
cardano-cli conway transaction build-raw \
  --tx-in 8690d7618bb88825d6ec7cfbe2676779b8f4633cb137a1c12cd31b4c53f90f32#0 \
  --tx-out addr_test1vp5cxztpc6hep9ds7fjgmle3l225tk8ske3rmwr9adu0m6qchmx5z+100000000 \
  --fee 0 \
  --out-file tx.json

cardano-cli conway transaction sign \
  --tx-body-file tx.json \
  --signing-key-file some-payment-key.sk \
  --out-file tx-signed.json

cat tx-signed.json | jq -c '{tag: "NewTx", transaction: .}'
```

This command generates a message suitable for submission to the `hydra-node` via a WebSocket connection. If `hydra-node` operates on the default port `4001`, the message can be submitted using `websocat`:

```shell
cat tx-signed.json | jq -c '{tag: "NewTx", transaction: .}' | websocat "ws://127.0.0.1:4001?history=no"
```

`Greetings` message will be displayed as always when calling the web socket api and the transaction will be validated by all connected `hydra-node` instances. It will result in either a `TxInvalid` message, providing a reason for rejection, or a `TxValid` message followed by a `SnapshotConfirmed`, updating the UTXO available in the head shortly after that.

The node looks up the spending, reference and collateral inputs in the head
for each transaction. It also checks that each new output has a unique
transaction ID and index pair across the entire head, including deposited outputs.

## Transactions executing Plutus scripts

Transactions executing Plutus scripts inside a head require at least one
collateral input, even when transaction fees are zero. Hydra uses Cardano's
ledger validation, which checks that collateral inputs are present separately
from checking the required collateral amount. Omitting them results in
`TxInvalid` with a validation error containing `NoCollateralInputs`.

Select an ADA-only, key-controlled UTxO from the head as collateral. If the
transaction already spends a suitable input, the same input can also serve as
collateral; a separate UTxO is unnecessary. With `cardano-cli`, pass its reference
using `--tx-in-collateral`, then sign the transaction with the key controlling
that input. Rebuild and re-sign any existing transaction after adding collateral.

The [withdraw-zero example](./withdraw-zero.md#withdraw-zero-transaction)
demonstrates using the same input for spending and collateral. This collateral
must exist inside the head; the node's layer 1 [fuel](../configuration.md#fuel-vs-funds)
does not provide it.
