--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-09 08:43:41.352577307 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 958.11 | n/a | 30.3 | 31.1 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 204.98 | 205.17 | 4.8 | 5.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 768.18 | n/a | 38.0 | 38.8 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 157.85 | 154.63 | 6.3 | 7.9 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 916.98 | n/a | 31.9 | 32.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 180.13 | 177.87 | 5.5 | 6.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 878.04 | n/a | 66.3 | 68.2 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 122.80 | 126.20 | 16.1 | 22.4 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 666.72 | n/a | 87.4 | 89.8 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 92.42 | 91.76 | 21.4 | 27.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 616.96 | n/a | 95.1 | 96.3 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 100.55 | 95.53 | 19.7 | 27.1 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 626.30 | n/a | 140.1 | 142.2 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 107.38 | 107.39 | 27.7 | 34.3 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 601.95 | n/a | 144.8 | 148.6 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 87.72 | 86.79 | 33.9 | 41.0 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 619.27 | n/a | 142.1 | 145.0 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 89.10 | 88.22 | 33.1 | 40.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 30.3 |
| _P99_ | 31.1ms |
| _P95_ | 31.1ms |
| _P50_ | 30.6ms |
| _Tx validation time p50 (ms)_ | 9.4 |
| _End-to-end TPS_ | 958.11 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 63.87 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.8 |
| _P99_ | 5.7ms |
| _P95_ | 5.3ms |
| _P50_ | 4.8ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 204.98 tx/s |
| _Sustained TPS_ | 205.17 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 204.98 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 38.0 |
| _P99_ | 38.9ms |
| _P95_ | 38.8ms |
| _P50_ | 38.3ms |
| _Tx validation time p50 (ms)_ | 12.4 |
| _End-to-end TPS_ | 768.18 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 51.21 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 175.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.3 |
| _P99_ | 15.0ms |
| _P95_ | 7.9ms |
| _P50_ | 5.8ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 157.85 tx/s |
| _Sustained TPS_ | 154.63 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 157.85 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 31.9 |
| _P99_ | 32.5ms |
| _P95_ | 32.5ms |
| _P50_ | 32.1ms |
| _Tx validation time p50 (ms)_ | 15.7 |
| _End-to-end TPS_ | 916.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 61.13 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.5 |
| _P99_ | 6.5ms |
| _P95_ | 6.4ms |
| _P50_ | 5.4ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 180.13 tx/s |
| _Sustained TPS_ | 177.87 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 180.13 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 66.3 |
| _P99_ | 68.2ms |
| _P95_ | 68.2ms |
| _P50_ | 66.1ms |
| _Tx validation time p50 (ms)_ | 30.7 |
| _End-to-end TPS_ | 878.04 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 29.27 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.1 |
| _P99_ | 26.3ms |
| _P95_ | 22.4ms |
| _P50_ | 15.5ms |
| _Tx validation time p50 (ms)_ | 4.0 |
| _End-to-end TPS_ | 122.80 tx/s |
| _Sustained TPS_ | 126.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 122.80 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 87.4 |
| _P99_ | 89.8ms |
| _P95_ | 89.8ms |
| _P50_ | 87.7ms |
| _Tx validation time p50 (ms)_ | 31.6 |
| _End-to-end TPS_ | 666.72 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.22 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.4 |
| _P99_ | 28.0ms |
| _P95_ | 27.5ms |
| _P50_ | 20.9ms |
| _Tx validation time p50 (ms)_ | 5.1 |
| _End-to-end TPS_ | 92.42 tx/s |
| _Sustained TPS_ | 91.76 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 92.42 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 95.1 |
| _P99_ | 96.4ms |
| _P95_ | 96.3ms |
| _P50_ | 95.6ms |
| _Tx validation time p50 (ms)_ | 29.9 |
| _End-to-end TPS_ | 616.96 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.57 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 19.7 |
| _P99_ | 34.7ms |
| _P95_ | 27.1ms |
| _P50_ | 19.3ms |
| _Tx validation time p50 (ms)_ | 5.1 |
| _End-to-end TPS_ | 100.55 tx/s |
| _Sustained TPS_ | 95.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 100.55 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 140.1 |
| _P99_ | 142.6ms |
| _P95_ | 142.2ms |
| _P50_ | 141.0ms |
| _Tx validation time p50 (ms)_ | 56.5 |
| _End-to-end TPS_ | 626.30 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.92 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 27.7 |
| _P99_ | 40.9ms |
| _P95_ | 34.3ms |
| _P50_ | 27.4ms |
| _Tx validation time p50 (ms)_ | 7.4 |
| _End-to-end TPS_ | 107.38 tx/s |
| _Sustained TPS_ | 107.39 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 71.58 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 144.8 |
| _P99_ | 148.7ms |
| _P95_ | 148.6ms |
| _P50_ | 147.8ms |
| _Tx validation time p50 (ms)_ | 50.0 |
| _End-to-end TPS_ | 601.95 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.38 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 33.9 |
| _P99_ | 44.7ms |
| _P95_ | 41.0ms |
| _P50_ | 33.8ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 87.72 tx/s |
| _Sustained TPS_ | 86.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 58.48 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 142.1 |
| _P99_ | 145.1ms |
| _P95_ | 145.0ms |
| _P50_ | 141.6ms |
| _Tx validation time p50 (ms)_ | 57.5 |
| _End-to-end TPS_ | 619.27 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.76 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 33.1 |
| _P99_ | 45.8ms |
| _P95_ | 40.2ms |
| _P50_ | 33.1ms |
| _Tx validation time p50 (ms)_ | 8.8 |
| _End-to-end TPS_ | 89.10 tx/s |
| _Sustained TPS_ | 88.22 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 60.39 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 176.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
