--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 22:37:47.008131729 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1092.83 | n/a | 26.9 | 27.3 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 256.92 | 264.61 | 3.8 | 5.2 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1219.18 | n/a | 24.1 | 24.4 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 190.19 | 193.12 | 5.2 | 7.5 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1297.60 | n/a | 22.6 | 22.9 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 226.49 | 223.46 | 4.4 | 6.0 |
| Nodes=2, Constant, fire and forget | 60 | 0.0 | 1325.83 | n/a | 43.9 | 45.1 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.3 | 171.58 | 169.29 | 11.5 | 16.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 1046.14 | n/a | 55.9 | 57.2 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 131.43 | 131.79 | 14.8 | 19.9 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1115.43 | n/a | 52.8 | 53.6 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.4 | 138.67 | 131.52 | 14.3 | 20.4 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 1010.79 | n/a | 87.4 | 88.2 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.7 | 134.63 | 133.98 | 22.0 | 28.3 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 821.51 | n/a | 107.4 | 108.2 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 112.67 | 112.43 | 26.3 | 32.8 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 884.40 | n/a | 99.8 | 101.6 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.8 | 118.54 | 115.07 | 24.7 | 32.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 26.9 |
| _P99_ | 27.3ms |
| _P95_ | 27.3ms |
| _P50_ | 27.1ms |
| _Tx validation time p50 (ms)_ | 8.1 |
| _End-to-end TPS_ | 1092.83 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 72.86 /s |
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
| _Avg. Confirmation Time (ms)_ | 3.8 |
| _P99_ | 5.7ms |
| _P95_ | 5.2ms |
| _P50_ | 3.6ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 256.92 tx/s |
| _Sustained TPS_ | 264.61 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 256.92 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 24.1 |
| _P99_ | 24.4ms |
| _P95_ | 24.4ms |
| _P50_ | 24.3ms |
| _Tx validation time p50 (ms)_ | 6.7 |
| _End-to-end TPS_ | 1219.18 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 81.28 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.2 |
| _P99_ | 11.1ms |
| _P95_ | 7.5ms |
| _P50_ | 4.6ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 190.19 tx/s |
| _Sustained TPS_ | 193.12 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 190.19 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 22.6 |
| _P99_ | 23.0ms |
| _P95_ | 22.9ms |
| _P50_ | 22.8ms |
| _Tx validation time p50 (ms)_ | 8.4 |
| _End-to-end TPS_ | 1297.60 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 86.51 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.4 |
| _P99_ | 6.4ms |
| _P95_ | 6.0ms |
| _P50_ | 4.2ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 226.49 tx/s |
| _Sustained TPS_ | 223.46 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 226.49 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 43.9 |
| _P99_ | 45.1ms |
| _P95_ | 45.1ms |
| _P50_ | 44.0ms |
| _Tx validation time p50 (ms)_ | 18.3 |
| _End-to-end TPS_ | 1325.83 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 44.19 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 11.5 |
| _P99_ | 21.2ms |
| _P95_ | 16.8ms |
| _P50_ | 10.6ms |
| _Tx validation time p50 (ms)_ | 2.8 |
| _End-to-end TPS_ | 171.58 tx/s |
| _Sustained TPS_ | 169.29 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 171.58 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 55.9 |
| _P99_ | 57.2ms |
| _P95_ | 57.2ms |
| _P50_ | 56.1ms |
| _Tx validation time p50 (ms)_ | 22.1 |
| _End-to-end TPS_ | 1046.14 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.87 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.8 |
| _P99_ | 23.7ms |
| _P95_ | 19.9ms |
| _P50_ | 14.0ms |
| _Tx validation time p50 (ms)_ | 4.1 |
| _End-to-end TPS_ | 131.43 tx/s |
| _Sustained TPS_ | 131.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 131.43 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 52.8 |
| _P99_ | 53.7ms |
| _P95_ | 53.6ms |
| _P50_ | 53.0ms |
| _Tx validation time p50 (ms)_ | 21.6 |
| _End-to-end TPS_ | 1115.43 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 37.18 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.3 |
| _P99_ | 22.6ms |
| _P95_ | 20.4ms |
| _P50_ | 13.7ms |
| _Tx validation time p50 (ms)_ | 4.1 |
| _End-to-end TPS_ | 138.67 tx/s |
| _Sustained TPS_ | 131.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 138.67 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 87.4 |
| _P99_ | 88.2ms |
| _P95_ | 88.2ms |
| _P50_ | 88.0ms |
| _Tx validation time p50 (ms)_ | 44.0 |
| _End-to-end TPS_ | 1010.79 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.46 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.0 |
| _P99_ | 31.1ms |
| _P95_ | 28.3ms |
| _P50_ | 21.7ms |
| _Tx validation time p50 (ms)_ | 5.9 |
| _End-to-end TPS_ | 134.63 tx/s |
| _Sustained TPS_ | 133.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 91.25 /s |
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
| _Avg. Confirmation Time (ms)_ | 107.4 |
| _P99_ | 108.2ms |
| _P95_ | 108.2ms |
| _P50_ | 107.8ms |
| _Tx validation time p50 (ms)_ | 36.0 |
| _End-to-end TPS_ | 821.51 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.26 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 26.3 |
| _P99_ | 34.1ms |
| _P95_ | 32.8ms |
| _P50_ | 25.6ms |
| _Tx validation time p50 (ms)_ | 7.9 |
| _End-to-end TPS_ | 112.67 tx/s |
| _Sustained TPS_ | 112.43 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 76.36 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 99.8 |
| _P99_ | 101.6ms |
| _P95_ | 101.6ms |
| _P50_ | 100.1ms |
| _Tx validation time p50 (ms)_ | 33.7 |
| _End-to-end TPS_ | 884.40 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.65 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 24.7 |
| _P99_ | 35.6ms |
| _P95_ | 32.2ms |
| _P50_ | 24.9ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 118.54 tx/s |
| _Sustained TPS_ | 115.07 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 81.66 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
