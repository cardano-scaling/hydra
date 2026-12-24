--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-24 18:09:10.321665553 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 825.94 | n/a | 35.4 | 36.1 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 178.47 | 178.02 | 5.5 | 7.4 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 808.79 | n/a | 36.1 | 37.0 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 146.03 | 148.68 | 6.8 | 9.4 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 702.47 | n/a | 41.5 | 42.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 147.89 | 150.48 | 6.7 | 10.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 707.70 | n/a | 82.7 | 84.5 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 110.80 | 108.53 | 17.8 | 23.5 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 694.71 | n/a | 84.4 | 86.1 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 93.67 | 91.79 | 21.1 | 26.2 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 656.60 | n/a | 89.7 | 91.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 92.08 | 88.00 | 21.5 | 27.9 |
| Nodes=3, Constant, fire and forget | 90 | 0.2 | 523.28 | n/a | 168.2 | 171.1 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 95.49 | 94.57 | 31.1 | 38.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 521.21 | n/a | 166.6 | 171.7 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.2 | 75.13 | 75.44 | 39.4 | 48.6 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 415.58 | n/a | 210.7 | 216.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 81.76 | 78.79 | 36.5 | 44.9 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 35.4 |
| _P99_ | 36.1ms |
| _P95_ | 36.1ms |
| _P50_ | 35.6ms |
| _Tx validation time p50 (ms)_ | 12.1 |
| _End-to-end TPS_ | 825.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 55.06 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.5 |
| _P99_ | 8.9ms |
| _P95_ | 7.4ms |
| _P50_ | 5.2ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 178.47 tx/s |
| _Sustained TPS_ | 178.02 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 178.47 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 36.1 |
| _P99_ | 37.0ms |
| _P95_ | 37.0ms |
| _P50_ | 36.4ms |
| _Tx validation time p50 (ms)_ | 11.7 |
| _End-to-end TPS_ | 808.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 53.92 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.8 |
| _P99_ | 10.8ms |
| _P95_ | 9.4ms |
| _P50_ | 6.5ms |
| _Tx validation time p50 (ms)_ | 2.1 |
| _End-to-end TPS_ | 146.03 tx/s |
| _Sustained TPS_ | 148.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 146.03 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 41.5 |
| _P99_ | 42.5ms |
| _P95_ | 42.5ms |
| _P50_ | 41.9ms |
| _Tx validation time p50 (ms)_ | 15.6 |
| _End-to-end TPS_ | 702.47 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 46.83 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.9 |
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
| _P99_ | 14.6ms |
| _P95_ | 10.8ms |
| _P50_ | 6.1ms |
| _Tx validation time p50 (ms)_ | 2.1 |
| _End-to-end TPS_ | 147.89 tx/s |
| _Sustained TPS_ | 150.48 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 147.89 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 82.7 |
| _P99_ | 84.6ms |
| _P95_ | 84.5ms |
| _P50_ | 83.2ms |
| _Tx validation time p50 (ms)_ | 30.3 |
| _End-to-end TPS_ | 707.70 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.59 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.8 |
| _P99_ | 24.2ms |
| _P95_ | 23.5ms |
| _P50_ | 17.7ms |
| _Tx validation time p50 (ms)_ | 4.8 |
| _End-to-end TPS_ | 110.80 tx/s |
| _Sustained TPS_ | 108.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 110.80 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 84.4 |
| _P99_ | 86.2ms |
| _P95_ | 86.1ms |
| _P50_ | 85.0ms |
| _Tx validation time p50 (ms)_ | 27.4 |
| _End-to-end TPS_ | 694.71 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.16 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.1 |
| _P99_ | 30.7ms |
| _P95_ | 26.2ms |
| _P50_ | 21.1ms |
| _Tx validation time p50 (ms)_ | 5.8 |
| _End-to-end TPS_ | 93.67 tx/s |
| _Sustained TPS_ | 91.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 93.67 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 183.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 89.7 |
| _P99_ | 91.3ms |
| _P95_ | 91.2ms |
| _P50_ | 89.5ms |
| _Tx validation time p50 (ms)_ | 36.2 |
| _End-to-end TPS_ | 656.60 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.89 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.5 |
| _P99_ | 33.7ms |
| _P95_ | 27.9ms |
| _P50_ | 21.6ms |
| _Tx validation time p50 (ms)_ | 7.3 |
| _End-to-end TPS_ | 92.08 tx/s |
| _Sustained TPS_ | 88.00 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 92.08 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 168.2 |
| _P99_ | 171.2ms |
| _P95_ | 171.1ms |
| _P50_ | 167.7ms |
| _Tx validation time p50 (ms)_ | 56.9 |
| _End-to-end TPS_ | 523.28 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.63 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 31.1 |
| _P99_ | 40.1ms |
| _P95_ | 38.4ms |
| _P50_ | 30.7ms |
| _Tx validation time p50 (ms)_ | 8.9 |
| _End-to-end TPS_ | 95.49 tx/s |
| _Sustained TPS_ | 94.57 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 64.72 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 166.6 |
| _P99_ | 171.8ms |
| _P95_ | 171.7ms |
| _P50_ | 168.5ms |
| _Tx validation time p50 (ms)_ | 61.2 |
| _End-to-end TPS_ | 521.21 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.58 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 39.4 |
| _P99_ | 52.4ms |
| _P95_ | 48.6ms |
| _P50_ | 39.1ms |
| _Tx validation time p50 (ms)_ | 11.8 |
| _End-to-end TPS_ | 75.13 tx/s |
| _Sustained TPS_ | 75.44 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 50.92 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 210.7 |
| _P99_ | 216.3ms |
| _P95_ | 216.2ms |
| _P50_ | 210.3ms |
| _Tx validation time p50 (ms)_ | 80.1 |
| _End-to-end TPS_ | 415.58 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 9.24 /s |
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
| _Avg. Confirmation Time (ms)_ | 36.5 |
| _P99_ | 46.8ms |
| _P95_ | 44.9ms |
| _P50_ | 36.2ms |
| _Tx validation time p50 (ms)_ | 10.4 |
| _End-to-end TPS_ | 81.76 tx/s |
| _Sustained TPS_ | 78.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 54.51 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
