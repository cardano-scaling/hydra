--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-08 15:10:37.692903771 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1046.83 | n/a | 28.1 | 28.5 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 170.58 | 171.96 | 5.8 | 6.8 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 916.35 | n/a | 32.0 | 32.5 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 148.27 | 148.32 | 6.7 | 8.2 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 915.81 | n/a | 32.1 | 32.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 148.61 | 146.61 | 6.7 | 8.5 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 916.72 | n/a | 63.8 | 64.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 134.03 | 133.07 | 14.8 | 19.1 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 826.79 | n/a | 71.2 | 72.3 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 95.68 | 94.75 | 20.7 | 27.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 849.70 | n/a | 69.4 | 70.4 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 105.17 | 100.90 | 18.9 | 25.5 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 698.88 | n/a | 126.0 | 128.1 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 111.67 | 113.85 | 26.4 | 34.5 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 598.65 | n/a | 147.3 | 149.6 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 91.65 | 92.74 | 32.1 | 40.1 |
| Nodes=3, Mixed, fire and forget | 90 | 0.3 | 324.96 | n/a | 271.8 | 276.0 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.9 | 95.19 | 91.96 | 31.1 | 38.7 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 28.1 |
| _P99_ | 28.6ms |
| _P95_ | 28.5ms |
| _P50_ | 28.3ms |
| _Tx validation time p50 (ms)_ | 9.9 |
| _End-to-end TPS_ | 1046.83 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 69.79 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.8 |
| _P99_ | 7.0ms |
| _P95_ | 6.8ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 170.58 tx/s |
| _Sustained TPS_ | 171.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 170.58 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 169.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 32.0 |
| _P99_ | 32.6ms |
| _P95_ | 32.5ms |
| _P50_ | 32.4ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 916.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 61.09 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.7 |
| _P99_ | 9.3ms |
| _P95_ | 8.2ms |
| _P50_ | 6.5ms |
| _Tx validation time p50 (ms)_ | 2.1 |
| _End-to-end TPS_ | 148.27 tx/s |
| _Sustained TPS_ | 148.32 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 148.27 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 32.1 |
| _P99_ | 32.6ms |
| _P95_ | 32.5ms |
| _P50_ | 32.4ms |
| _Tx validation time p50 (ms)_ | 12.7 |
| _End-to-end TPS_ | 915.81 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 61.05 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.7 |
| _P99_ | 11.0ms |
| _P95_ | 8.5ms |
| _P50_ | 6.4ms |
| _Tx validation time p50 (ms)_ | 2.1 |
| _End-to-end TPS_ | 148.61 tx/s |
| _Sustained TPS_ | 146.61 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 148.61 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 63.8 |
| _P99_ | 65.0ms |
| _P95_ | 64.6ms |
| _P50_ | 64.1ms |
| _Tx validation time p50 (ms)_ | 21.1 |
| _End-to-end TPS_ | 916.72 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 30.56 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.8 |
| _P99_ | 22.2ms |
| _P95_ | 19.1ms |
| _P50_ | 14.1ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 134.03 tx/s |
| _Sustained TPS_ | 133.07 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 134.03 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 71.2 |
| _P99_ | 72.4ms |
| _P95_ | 72.3ms |
| _P50_ | 71.6ms |
| _Tx validation time p50 (ms)_ | 26.6 |
| _End-to-end TPS_ | 826.79 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.56 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.7 |
| _P99_ | 33.0ms |
| _P95_ | 27.5ms |
| _P50_ | 20.4ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 95.68 tx/s |
| _Sustained TPS_ | 94.75 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 95.68 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 69.4 |
| _P99_ | 70.4ms |
| _P95_ | 70.4ms |
| _P50_ | 69.7ms |
| _Tx validation time p50 (ms)_ | 24.6 |
| _End-to-end TPS_ | 849.70 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 28.32 /s |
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
| _Avg. Confirmation Time (ms)_ | 18.9 |
| _P99_ | 34.9ms |
| _P95_ | 25.5ms |
| _P50_ | 18.5ms |
| _Tx validation time p50 (ms)_ | 6.5 |
| _End-to-end TPS_ | 105.17 tx/s |
| _Sustained TPS_ | 100.90 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 105.17 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 126.0 |
| _P99_ | 128.1ms |
| _P95_ | 128.1ms |
| _P50_ | 127.4ms |
| _Tx validation time p50 (ms)_ | 44.1 |
| _End-to-end TPS_ | 698.88 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.53 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 26.4 |
| _P99_ | 36.6ms |
| _P95_ | 34.5ms |
| _P50_ | 25.8ms |
| _Tx validation time p50 (ms)_ | 7.1 |
| _End-to-end TPS_ | 111.67 tx/s |
| _Sustained TPS_ | 113.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 75.68 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 177.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 147.3 |
| _P99_ | 149.8ms |
| _P95_ | 149.6ms |
| _P50_ | 147.4ms |
| _Tx validation time p50 (ms)_ | 49.1 |
| _End-to-end TPS_ | 598.65 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.30 /s |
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
| _Avg. Confirmation Time (ms)_ | 32.1 |
| _P99_ | 41.3ms |
| _P95_ | 40.1ms |
| _P50_ | 31.7ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 91.65 tx/s |
| _Sustained TPS_ | 92.74 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 62.12 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 271.8 |
| _P99_ | 276.1ms |
| _P95_ | 276.0ms |
| _P50_ | 271.3ms |
| _Tx validation time p50 (ms)_ | 41.4 |
| _End-to-end TPS_ | 324.96 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 7.22 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 31.1 |
| _P99_ | 42.7ms |
| _P95_ | 38.7ms |
| _P50_ | 31.1ms |
| _Tx validation time p50 (ms)_ | 8.8 |
| _End-to-end TPS_ | 95.19 tx/s |
| _Sustained TPS_ | 91.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 64.52 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
