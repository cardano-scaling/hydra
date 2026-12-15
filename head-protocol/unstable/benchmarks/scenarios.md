--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-15 15:11:32.457684661 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 935.89 | n/a | 31.4 | 31.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 153.63 | 158.39 | 6.4 | 7.7 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 887.02 | n/a | 33.1 | 33.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 133.68 | 134.13 | 7.4 | 8.7 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 869.08 | n/a | 33.9 | 34.4 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 138.89 | 137.35 | 7.1 | 8.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 909.05 | n/a | 64.8 | 65.3 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 117.61 | 122.86 | 16.8 | 21.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 734.88 | n/a | 79.9 | 81.4 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 95.55 | 97.26 | 20.7 | 29.3 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 702.36 | n/a | 83.8 | 85.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 91.86 | 88.64 | 21.4 | 30.3 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 634.97 | n/a | 137.8 | 140.5 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 98.79 | 101.63 | 30.1 | 38.0 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 631.91 | n/a | 138.1 | 142.1 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 83.85 | 82.66 | 35.2 | 43.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 668.20 | n/a | 130.5 | 134.4 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 85.57 | 83.88 | 34.6 | 43.1 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 31.4 |
| _P99_ | 31.8ms |
| _P95_ | 31.8ms |
| _P50_ | 31.7ms |
| _Tx validation time p50 (ms)_ | 11.8 |
| _End-to-end TPS_ | 935.89 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 62.39 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.4 |
| _P99_ | 9.2ms |
| _P95_ | 7.7ms |
| _P50_ | 6.2ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 153.63 tx/s |
| _Sustained TPS_ | 158.39 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 153.63 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.1 |
| _P99_ | 33.6ms |
| _P95_ | 33.6ms |
| _P50_ | 33.4ms |
| _Tx validation time p50 (ms)_ | 11.8 |
| _End-to-end TPS_ | 887.02 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 59.13 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 7.4 |
| _P99_ | 9.7ms |
| _P95_ | 8.7ms |
| _P50_ | 7.2ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 133.68 tx/s |
| _Sustained TPS_ | 134.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 133.68 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.9 |
| _P99_ | 34.4ms |
| _P95_ | 34.4ms |
| _P50_ | 34.2ms |
| _Tx validation time p50 (ms)_ | 12.7 |
| _End-to-end TPS_ | 869.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 57.94 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 7.1 |
| _P99_ | 10.7ms |
| _P95_ | 8.8ms |
| _P50_ | 6.9ms |
| _Tx validation time p50 (ms)_ | 2.4 |
| _End-to-end TPS_ | 138.89 tx/s |
| _Sustained TPS_ | 137.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 138.89 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 64.8 |
| _P99_ | 65.3ms |
| _P95_ | 65.3ms |
| _P50_ | 65.1ms |
| _Tx validation time p50 (ms)_ | 23.6 |
| _End-to-end TPS_ | 909.05 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 30.30 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.8 |
| _P99_ | 28.3ms |
| _P95_ | 21.8ms |
| _P50_ | 15.9ms |
| _Tx validation time p50 (ms)_ | 4.4 |
| _End-to-end TPS_ | 117.61 tx/s |
| _Sustained TPS_ | 122.86 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 117.61 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 79.9 |
| _P99_ | 81.5ms |
| _P95_ | 81.4ms |
| _P50_ | 80.2ms |
| _Tx validation time p50 (ms)_ | 24.4 |
| _End-to-end TPS_ | 734.88 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.50 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.7 |
| _P99_ | 29.7ms |
| _P95_ | 29.3ms |
| _P50_ | 20.4ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 95.55 tx/s |
| _Sustained TPS_ | 97.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 95.55 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 83.8 |
| _P99_ | 85.2ms |
| _P95_ | 85.2ms |
| _P50_ | 84.2ms |
| _Tx validation time p50 (ms)_ | 26.1 |
| _End-to-end TPS_ | 702.36 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.41 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.4 |
| _P99_ | 39.4ms |
| _P95_ | 30.3ms |
| _P50_ | 20.5ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 91.86 tx/s |
| _Sustained TPS_ | 88.64 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 91.86 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 137.8 |
| _P99_ | 140.6ms |
| _P95_ | 140.5ms |
| _P50_ | 137.8ms |
| _Tx validation time p50 (ms)_ | 46.1 |
| _End-to-end TPS_ | 634.97 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.11 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.1 |
| _P99_ | 41.8ms |
| _P95_ | 38.0ms |
| _P50_ | 28.8ms |
| _Tx validation time p50 (ms)_ | 7.9 |
| _End-to-end TPS_ | 98.79 tx/s |
| _Sustained TPS_ | 101.63 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 65.86 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 176.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 138.1 |
| _P99_ | 142.2ms |
| _P95_ | 142.1ms |
| _P50_ | 138.3ms |
| _Tx validation time p50 (ms)_ | 77.4 |
| _End-to-end TPS_ | 631.91 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.04 /s |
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
| _Avg. Confirmation Time (ms)_ | 35.2 |
| _P99_ | 45.7ms |
| _P95_ | 43.2ms |
| _P50_ | 35.3ms |
| _Tx validation time p50 (ms)_ | 10.0 |
| _End-to-end TPS_ | 83.85 tx/s |
| _Sustained TPS_ | 82.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 56.83 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 130.5 |
| _P99_ | 134.4ms |
| _P95_ | 134.4ms |
| _P50_ | 130.0ms |
| _Tx validation time p50 (ms)_ | 50.8 |
| _End-to-end TPS_ | 668.20 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.85 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.6 |
| _P99_ | 63.4ms |
| _P95_ | 43.1ms |
| _P50_ | 33.9ms |
| _Tx validation time p50 (ms)_ | 9.3 |
| _End-to-end TPS_ | 85.57 tx/s |
| _Sustained TPS_ | 83.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 58.00 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
