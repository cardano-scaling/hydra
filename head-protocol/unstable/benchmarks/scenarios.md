--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-09 15:36:16.320095887 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 852.00 | n/a | 34.3 | 34.9 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 127.06 | 127.69 | 7.8 | 10.6 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 746.94 | n/a | 39.3 | 39.9 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.3 | 114.16 | 117.51 | 8.7 | 11.7 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 870.69 | n/a | 33.6 | 34.0 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 127.49 | 127.76 | 7.8 | 10.2 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 787.72 | n/a | 74.3 | 75.5 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.6 | 104.00 | 104.91 | 19.0 | 26.7 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 696.97 | n/a | 84.1 | 85.8 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 81.19 | 80.42 | 24.3 | 30.8 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 691.25 | n/a | 85.2 | 86.5 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 89.62 | 90.30 | 22.1 | 29.5 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 668.68 | n/a | 131.3 | 133.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.0 | 86.02 | 86.83 | 34.2 | 42.5 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 508.32 | n/a | 173.0 | 175.2 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.2 | 73.17 | 71.85 | 40.2 | 46.9 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 596.70 | n/a | 148.7 | 150.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.2 | 76.89 | 76.11 | 38.7 | 47.0 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.3 |
| _P99_ | 35.0ms |
| _P95_ | 34.9ms |
| _P50_ | 34.6ms |
| _Tx validation time p50 (ms)_ | 14.0 |
| _End-to-end TPS_ | 852.00 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.80 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 7.8 |
| _P99_ | 11.6ms |
| _P95_ | 10.6ms |
| _P50_ | 7.6ms |
| _Tx validation time p50 (ms)_ | 2.8 |
| _End-to-end TPS_ | 127.06 tx/s |
| _Sustained TPS_ | 127.69 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 127.06 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 39.3 |
| _P99_ | 39.9ms |
| _P95_ | 39.9ms |
| _P50_ | 39.6ms |
| _Tx validation time p50 (ms)_ | 14.8 |
| _End-to-end TPS_ | 746.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 49.80 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 8.7 |
| _P99_ | 12.0ms |
| _P95_ | 11.7ms |
| _P50_ | 8.3ms |
| _Tx validation time p50 (ms)_ | 2.6 |
| _End-to-end TPS_ | 114.16 tx/s |
| _Sustained TPS_ | 117.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 114.16 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.6 |
| _P99_ | 34.2ms |
| _P95_ | 34.0ms |
| _P50_ | 33.9ms |
| _Tx validation time p50 (ms)_ | 12.2 |
| _End-to-end TPS_ | 870.69 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 58.05 /s |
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
| _Avg. Confirmation Time (ms)_ | 7.8 |
| _P99_ | 11.0ms |
| _P95_ | 10.2ms |
| _P50_ | 7.4ms |
| _Tx validation time p50 (ms)_ | 2.4 |
| _End-to-end TPS_ | 127.49 tx/s |
| _Sustained TPS_ | 127.76 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 127.49 /s |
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
| _Avg. Confirmation Time (ms)_ | 74.3 |
| _P99_ | 75.8ms |
| _P95_ | 75.5ms |
| _P50_ | 74.6ms |
| _Tx validation time p50 (ms)_ | 29.9 |
| _End-to-end TPS_ | 787.72 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.26 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 19.0 |
| _P99_ | 29.0ms |
| _P95_ | 26.7ms |
| _P50_ | 18.0ms |
| _Tx validation time p50 (ms)_ | 4.9 |
| _End-to-end TPS_ | 104.00 tx/s |
| _Sustained TPS_ | 104.91 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 104.00 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 84.1 |
| _P99_ | 85.9ms |
| _P95_ | 85.8ms |
| _P50_ | 84.5ms |
| _Tx validation time p50 (ms)_ | 36.6 |
| _End-to-end TPS_ | 696.97 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.23 /s |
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
| _Avg. Confirmation Time (ms)_ | 24.3 |
| _P99_ | 34.6ms |
| _P95_ | 30.8ms |
| _P50_ | 23.8ms |
| _Tx validation time p50 (ms)_ | 7.9 |
| _End-to-end TPS_ | 81.19 tx/s |
| _Sustained TPS_ | 80.42 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 81.19 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 85.2 |
| _P99_ | 86.6ms |
| _P95_ | 86.5ms |
| _P50_ | 85.7ms |
| _Tx validation time p50 (ms)_ | 33.4 |
| _End-to-end TPS_ | 691.25 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.04 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.1 |
| _P99_ | 31.3ms |
| _P95_ | 29.5ms |
| _P50_ | 21.4ms |
| _Tx validation time p50 (ms)_ | 5.9 |
| _End-to-end TPS_ | 89.62 tx/s |
| _Sustained TPS_ | 90.30 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 89.62 /s |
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
| _Avg. Confirmation Time (ms)_ | 131.3 |
| _P99_ | 133.4ms |
| _P95_ | 133.3ms |
| _P50_ | 132.9ms |
| _Tx validation time p50 (ms)_ | 54.6 |
| _End-to-end TPS_ | 668.68 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.86 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.2 |
| _P99_ | 43.7ms |
| _P95_ | 42.5ms |
| _P50_ | 34.3ms |
| _Tx validation time p50 (ms)_ | 9.3 |
| _End-to-end TPS_ | 86.02 tx/s |
| _Sustained TPS_ | 86.83 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 58.31 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 173.0 |
| _P99_ | 175.4ms |
| _P95_ | 175.2ms |
| _P50_ | 173.6ms |
| _Tx validation time p50 (ms)_ | 59.9 |
| _End-to-end TPS_ | 508.32 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.30 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 40.2 |
| _P99_ | 56.2ms |
| _P95_ | 46.9ms |
| _P50_ | 40.1ms |
| _Tx validation time p50 (ms)_ | 10.9 |
| _End-to-end TPS_ | 73.17 tx/s |
| _Sustained TPS_ | 71.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 49.59 /s |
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
| _Avg. Confirmation Time (ms)_ | 148.7 |
| _P99_ | 150.2ms |
| _P95_ | 150.2ms |
| _P50_ | 148.9ms |
| _Tx validation time p50 (ms)_ | 46.8 |
| _End-to-end TPS_ | 596.70 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.26 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 38.7 |
| _P99_ | 49.8ms |
| _P95_ | 47.0ms |
| _P50_ | 37.6ms |
| _Tx validation time p50 (ms)_ | 11.0 |
| _End-to-end TPS_ | 76.89 tx/s |
| _Sustained TPS_ | 76.11 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 52.11 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
