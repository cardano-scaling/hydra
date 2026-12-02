--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-02 09:40:42.244430692 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 867.07 | n/a | 33.9 | 34.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 148.30 | 150.64 | 6.7 | 8.6 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 870.93 | n/a | 33.7 | 34.2 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 130.92 | 137.65 | 7.6 | 9.3 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 859.82 | n/a | 34.2 | 34.7 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 141.40 | 141.00 | 7.0 | 8.5 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 886.31 | n/a | 66.4 | 67.5 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 123.44 | 125.45 | 16.0 | 20.7 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 743.72 | n/a | 78.9 | 79.8 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 96.32 | 97.26 | 20.5 | 24.7 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 898.24 | n/a | 64.1 | 65.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 98.68 | 96.45 | 20.0 | 26.1 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 717.94 | n/a | 122.9 | 124.1 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 106.94 | 108.38 | 27.8 | 33.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 594.51 | n/a | 142.5 | 151.1 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 85.41 | 84.04 | 34.9 | 41.5 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 633.17 | n/a | 137.7 | 141.8 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 88.82 | 86.46 | 33.4 | 41.7 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.9 |
| _P99_ | 34.4ms |
| _P95_ | 34.4ms |
| _P50_ | 34.2ms |
| _Tx validation time p50 (ms)_ | 15.5 |
| _End-to-end TPS_ | 867.07 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 57.80 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.7 |
| _P99_ | 9.9ms |
| _P95_ | 8.6ms |
| _P50_ | 6.4ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 148.30 tx/s |
| _Sustained TPS_ | 150.64 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 148.30 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 170.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.7 |
| _P99_ | 34.3ms |
| _P95_ | 34.2ms |
| _P50_ | 34.0ms |
| _Tx validation time p50 (ms)_ | 11.7 |
| _End-to-end TPS_ | 870.93 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 58.06 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 7.6 |
| _P99_ | 12.4ms |
| _P95_ | 9.3ms |
| _P50_ | 7.3ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 130.92 tx/s |
| _Sustained TPS_ | 137.65 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 130.92 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.2 |
| _P99_ | 34.7ms |
| _P95_ | 34.7ms |
| _P50_ | 34.4ms |
| _Tx validation time p50 (ms)_ | 13.7 |
| _End-to-end TPS_ | 859.82 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 57.32 /s |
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
| _Avg. Confirmation Time (ms)_ | 7.0 |
| _P99_ | 9.9ms |
| _P95_ | 8.5ms |
| _P50_ | 6.8ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 141.40 tx/s |
| _Sustained TPS_ | 141.00 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 141.40 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 170.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 66.4 |
| _P99_ | 67.6ms |
| _P95_ | 67.5ms |
| _P50_ | 66.3ms |
| _Tx validation time p50 (ms)_ | 23.2 |
| _End-to-end TPS_ | 886.31 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 29.54 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 170.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.0 |
| _P99_ | 22.5ms |
| _P95_ | 20.7ms |
| _P50_ | 15.3ms |
| _Tx validation time p50 (ms)_ | 3.8 |
| _End-to-end TPS_ | 123.44 tx/s |
| _Sustained TPS_ | 125.45 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 123.44 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 78.9 |
| _P99_ | 80.2ms |
| _P95_ | 79.8ms |
| _P50_ | 79.2ms |
| _Tx validation time p50 (ms)_ | 23.0 |
| _End-to-end TPS_ | 743.72 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.79 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.5 |
| _P99_ | 27.3ms |
| _P95_ | 24.7ms |
| _P50_ | 20.4ms |
| _Tx validation time p50 (ms)_ | 7.2 |
| _End-to-end TPS_ | 96.32 tx/s |
| _Sustained TPS_ | 97.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 96.32 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 64.1 |
| _P99_ | 65.9ms |
| _P95_ | 65.2ms |
| _P50_ | 64.4ms |
| _Tx validation time p50 (ms)_ | 25.1 |
| _End-to-end TPS_ | 898.24 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 29.94 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 170.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.0 |
| _P99_ | 27.5ms |
| _P95_ | 26.1ms |
| _P50_ | 19.4ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 98.68 tx/s |
| _Sustained TPS_ | 96.45 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 98.68 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 122.9 |
| _P99_ | 124.2ms |
| _P95_ | 124.1ms |
| _P50_ | 123.5ms |
| _Tx validation time p50 (ms)_ | 50.1 |
| _End-to-end TPS_ | 717.94 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.95 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 171.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 27.8 |
| _P99_ | 35.8ms |
| _P95_ | 33.8ms |
| _P50_ | 27.6ms |
| _Tx validation time p50 (ms)_ | 7.3 |
| _End-to-end TPS_ | 106.94 tx/s |
| _Sustained TPS_ | 108.38 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 71.29 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 171.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 142.5 |
| _P99_ | 151.1ms |
| _P95_ | 151.1ms |
| _P50_ | 140.3ms |
| _Tx validation time p50 (ms)_ | 63.0 |
| _End-to-end TPS_ | 594.51 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.21 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.9 |
| _P99_ | 42.9ms |
| _P95_ | 41.5ms |
| _P50_ | 35.2ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 85.41 tx/s |
| _Sustained TPS_ | 84.04 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 56.94 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 137.7 |
| _P99_ | 141.9ms |
| _P95_ | 141.8ms |
| _P50_ | 137.1ms |
| _Tx validation time p50 (ms)_ | 49.5 |
| _End-to-end TPS_ | 633.17 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.07 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 33.4 |
| _P99_ | 44.8ms |
| _P95_ | 41.7ms |
| _P50_ | 33.2ms |
| _Tx validation time p50 (ms)_ | 9.8 |
| _End-to-end TPS_ | 88.82 tx/s |
| _Sustained TPS_ | 86.46 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 60.20 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
