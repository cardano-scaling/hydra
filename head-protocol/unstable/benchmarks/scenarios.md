--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 17:40:26.262750699 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.1 | 483.55 | n/a | 61.3 | 61.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.9 | 34.73 | 39.25 | 28.7 | 142.2 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 731.44 | n/a | 40.3 | 40.8 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.6 | 49.75 | 49.16 | 20.0 | 78.8 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 845.58 | n/a | 34.7 | 35.3 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.4 | 82.56 | 164.02 | 12.0 | 14.9 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 574.12 | n/a | 103.1 | 104.3 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.6 | 96.75 | 100.68 | 20.5 | 41.7 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 458.04 | n/a | 97.8 | 128.9 |
| Nodes=2, Growing, wait for tx valid | 60 | 1.5 | 39.96 | 40.25 | 49.8 | 184.2 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 618.34 | n/a | 94.9 | 96.8 |
| Nodes=2, Mixed, wait for tx valid | 60 | 2.8 | 21.71 | 28.62 | 91.0 | 322.6 |
| Nodes=3, Constant, fire and forget | 90 | 0.6 | 157.88 | n/a | 479.0 | 569.7 |
| Nodes=3, Constant, wait for tx valid | 90 | 3.7 | 24.66 | 23.85 | 117.7 | 355.7 |
| Nodes=3, Growing, fire and forget | 90 | 0.3 | 266.04 | n/a | 329.7 | 337.0 |
| Nodes=3, Growing, wait for tx valid | 90 | 2.2 | 41.56 | 37.53 | 71.6 | 282.0 |
| Nodes=3, Mixed, fire and forget | 90 | 0.3 | 262.72 | n/a | 338.3 | 341.6 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.5 | 58.88 | 58.53 | 49.1 | 139.6 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 61.3 |
| _P99_ | 61.8ms |
| _P95_ | 61.8ms |
| _P50_ | 61.5ms |
| _Tx validation time p50 (ms)_ | 41.4 |
| _End-to-end TPS_ | 483.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 32.24 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.7 |
| _P99_ | 203.3ms |
| _P95_ | 142.2ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 34.73 tx/s |
| _Sustained TPS_ | 39.25 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 34.73 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 40.3 |
| _P99_ | 40.8ms |
| _P95_ | 40.8ms |
| _P50_ | 40.6ms |
| _Tx validation time p50 (ms)_ | 12.4 |
| _End-to-end TPS_ | 731.44 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 48.76 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.0 |
| _P99_ | 133.4ms |
| _P95_ | 78.8ms |
| _P50_ | 6.3ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 49.75 tx/s |
| _Sustained TPS_ | 49.16 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 49.75 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 184.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.7 |
| _P99_ | 35.3ms |
| _P95_ | 35.3ms |
| _P50_ | 35.0ms |
| _Tx validation time p50 (ms)_ | 11.2 |
| _End-to-end TPS_ | 845.58 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.37 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 12.0 |
| _P99_ | 143.2ms |
| _P95_ | 14.9ms |
| _P50_ | 5.1ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 82.56 tx/s |
| _Sustained TPS_ | 164.02 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 82.56 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 103.1 |
| _P99_ | 104.4ms |
| _P95_ | 104.3ms |
| _P50_ | 103.4ms |
| _Tx validation time p50 (ms)_ | 55.7 |
| _End-to-end TPS_ | 574.12 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.14 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.5 |
| _P99_ | 50.6ms |
| _P95_ | 41.7ms |
| _P50_ | 17.8ms |
| _Tx validation time p50 (ms)_ | 4.2 |
| _End-to-end TPS_ | 96.75 tx/s |
| _Sustained TPS_ | 100.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 96.75 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 97.8 |
| _P99_ | 129.8ms |
| _P95_ | 128.9ms |
| _P50_ | 98.0ms |
| _Tx validation time p50 (ms)_ | 26.8 |
| _End-to-end TPS_ | 458.04 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.27 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 177.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 49.8 |
| _P99_ | 204.0ms |
| _P95_ | 184.2ms |
| _P50_ | 22.3ms |
| _Tx validation time p50 (ms)_ | 5.5 |
| _End-to-end TPS_ | 39.96 tx/s |
| _Sustained TPS_ | 40.25 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 39.96 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 94.9 |
| _P99_ | 96.9ms |
| _P95_ | 96.8ms |
| _P50_ | 95.8ms |
| _Tx validation time p50 (ms)_ | 22.2 |
| _End-to-end TPS_ | 618.34 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.61 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 91.0 |
| _P99_ | 546.5ms |
| _P95_ | 322.6ms |
| _P50_ | 27.6ms |
| _Tx validation time p50 (ms)_ | 6.1 |
| _End-to-end TPS_ | 21.71 tx/s |
| _Sustained TPS_ | 28.62 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 21.71 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 479.0 |
| _P99_ | 569.8ms |
| _P95_ | 569.7ms |
| _P50_ | 567.2ms |
| _Tx validation time p50 (ms)_ | 85.2 |
| _End-to-end TPS_ | 157.88 tx/s |
| _Backlog drain time (s)_ | 0.6 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 3.51 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 117.7 |
| _P99_ | 425.5ms |
| _P95_ | 355.7ms |
| _P50_ | 64.7ms |
| _Tx validation time p50 (ms)_ | 7.9 |
| _End-to-end TPS_ | 24.66 tx/s |
| _Sustained TPS_ | 23.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 63 |
| _Snapshots per second_ | 17.26 /s |
| _Avg txs per snapshot_ | 1.4 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 329.7 |
| _P99_ | 337.1ms |
| _P95_ | 337.0ms |
| _P50_ | 334.1ms |
| _Tx validation time p50 (ms)_ | 94.4 |
| _End-to-end TPS_ | 266.04 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 5.91 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 71.6 |
| _P99_ | 314.8ms |
| _P95_ | 282.0ms |
| _P50_ | 36.7ms |
| _Tx validation time p50 (ms)_ | 9.1 |
| _End-to-end TPS_ | 41.56 tx/s |
| _Sustained TPS_ | 37.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 28.17 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 178.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 338.3 |
| _P99_ | 341.8ms |
| _P95_ | 341.6ms |
| _P50_ | 341.0ms |
| _Tx validation time p50 (ms)_ | 34.3 |
| _End-to-end TPS_ | 262.72 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 5.84 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 49.1 |
| _P99_ | 269.7ms |
| _P95_ | 139.6ms |
| _P50_ | 30.8ms |
| _Tx validation time p50 (ms)_ | 8.6 |
| _End-to-end TPS_ | 58.88 tx/s |
| _Sustained TPS_ | 58.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 40.56 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
