--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 20:29:40.082038365 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1226.04 | n/a | 23.9 | 24.3 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 214.18 | 211.85 | 4.6 | 5.9 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1044.74 | n/a | 28.0 | 28.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 157.01 | 150.92 | 6.3 | 13.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1011.02 | n/a | 29.0 | 29.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 193.49 | 190.95 | 5.1 | 5.9 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 1038.75 | n/a | 56.4 | 57.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 149.61 | 147.27 | 13.2 | 17.4 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 774.45 | n/a | 75.9 | 77.3 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 116.63 | 114.13 | 17.0 | 23.4 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 829.78 | n/a | 70.3 | 72.1 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 112.05 | 111.54 | 17.7 | 25.0 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 845.05 | n/a | 102.1 | 105.0 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 118.36 | 122.94 | 25.1 | 32.9 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 718.97 | n/a | 122.3 | 124.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.9 | 97.81 | 97.88 | 30.1 | 36.3 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 742.58 | n/a | 118.3 | 119.7 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.8 | 106.96 | 104.41 | 27.7 | 34.4 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 23.9 |
| _P99_ | 24.3ms |
| _P95_ | 24.3ms |
| _P50_ | 24.1ms |
| _Tx validation time p50 (ms)_ | 8.5 |
| _End-to-end TPS_ | 1226.04 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 81.74 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.6 |
| _P99_ | 6.2ms |
| _P95_ | 5.9ms |
| _P50_ | 4.4ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 214.18 tx/s |
| _Sustained TPS_ | 211.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 214.18 /s |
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
| _Avg. Confirmation Time (ms)_ | 28.0 |
| _P99_ | 28.6ms |
| _P95_ | 28.6ms |
| _P50_ | 28.3ms |
| _Tx validation time p50 (ms)_ | 10.4 |
| _End-to-end TPS_ | 1044.74 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 69.65 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.3 |
| _P99_ | 21.8ms |
| _P95_ | 13.6ms |
| _P50_ | 5.2ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 157.01 tx/s |
| _Sustained TPS_ | 150.92 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 157.01 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.0 |
| _P99_ | 29.5ms |
| _P95_ | 29.5ms |
| _P50_ | 29.3ms |
| _Tx validation time p50 (ms)_ | 11.1 |
| _End-to-end TPS_ | 1011.02 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 67.40 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.1 |
| _P99_ | 10.7ms |
| _P95_ | 5.9ms |
| _P50_ | 4.8ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 193.49 tx/s |
| _Sustained TPS_ | 190.95 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 193.49 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 56.4 |
| _P99_ | 57.7ms |
| _P95_ | 57.6ms |
| _P50_ | 56.7ms |
| _Tx validation time p50 (ms)_ | 18.1 |
| _End-to-end TPS_ | 1038.75 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.62 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.2 |
| _P99_ | 18.4ms |
| _P95_ | 17.4ms |
| _P50_ | 12.7ms |
| _Tx validation time p50 (ms)_ | 3.8 |
| _End-to-end TPS_ | 149.61 tx/s |
| _Sustained TPS_ | 147.27 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 149.61 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 75.9 |
| _P99_ | 77.3ms |
| _P95_ | 77.3ms |
| _P50_ | 76.2ms |
| _Tx validation time p50 (ms)_ | 24.6 |
| _End-to-end TPS_ | 774.45 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.82 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.0 |
| _P99_ | 25.5ms |
| _P95_ | 23.4ms |
| _P50_ | 16.8ms |
| _Tx validation time p50 (ms)_ | 4.8 |
| _End-to-end TPS_ | 116.63 tx/s |
| _Sustained TPS_ | 114.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 116.63 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 183.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 70.3 |
| _P99_ | 72.1ms |
| _P95_ | 72.1ms |
| _P50_ | 70.7ms |
| _Tx validation time p50 (ms)_ | 19.0 |
| _End-to-end TPS_ | 829.78 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.66 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.7 |
| _P99_ | 28.8ms |
| _P95_ | 25.0ms |
| _P50_ | 17.1ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 112.05 tx/s |
| _Sustained TPS_ | 111.54 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 112.05 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 102.1 |
| _P99_ | 105.1ms |
| _P95_ | 105.0ms |
| _P50_ | 103.1ms |
| _Tx validation time p50 (ms)_ | 35.5 |
| _End-to-end TPS_ | 845.05 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.78 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 25.1 |
| _P99_ | 41.5ms |
| _P95_ | 32.9ms |
| _P50_ | 24.9ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 118.36 tx/s |
| _Sustained TPS_ | 122.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 80.22 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 178.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 122.3 |
| _P99_ | 124.6ms |
| _P95_ | 124.5ms |
| _P50_ | 123.5ms |
| _Tx validation time p50 (ms)_ | 37.0 |
| _End-to-end TPS_ | 718.97 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.98 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.1 |
| _P99_ | 38.8ms |
| _P95_ | 36.3ms |
| _P50_ | 30.2ms |
| _Tx validation time p50 (ms)_ | 8.9 |
| _End-to-end TPS_ | 97.81 tx/s |
| _Sustained TPS_ | 97.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 66.29 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 177.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 118.3 |
| _P99_ | 119.9ms |
| _P95_ | 119.7ms |
| _P50_ | 119.1ms |
| _Tx validation time p50 (ms)_ | 45.0 |
| _End-to-end TPS_ | 742.58 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 16.50 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 27.7 |
| _P99_ | 36.7ms |
| _P95_ | 34.4ms |
| _P50_ | 27.8ms |
| _Tx validation time p50 (ms)_ | 7.8 |
| _End-to-end TPS_ | 106.96 tx/s |
| _Sustained TPS_ | 104.41 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 72.49 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
