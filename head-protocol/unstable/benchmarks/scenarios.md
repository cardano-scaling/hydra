--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-23 10:45:32.664827443 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 816.79 | n/a | 35.9 | 36.5 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 174.19 | 173.48 | 5.7 | 7.2 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 763.12 | n/a | 38.3 | 39.1 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 146.12 | 147.01 | 6.8 | 8.9 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 612.27 | n/a | 47.5 | 48.8 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 151.33 | 148.12 | 6.5 | 9.2 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 802.04 | n/a | 73.1 | 74.5 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 112.91 | 110.56 | 17.5 | 22.6 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 561.68 | n/a | 104.6 | 106.6 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 83.20 | 81.25 | 23.7 | 33.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 604.84 | n/a | 96.7 | 98.9 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 86.58 | 83.81 | 22.7 | 30.6 |
| Nodes=3, Constant, fire and forget | 90 | 0.2 | 534.66 | n/a | 164.9 | 167.6 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.0 | 90.25 | 87.38 | 32.9 | 42.0 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 490.23 | n/a | 179.4 | 182.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.2 | 75.30 | 74.07 | 39.0 | 47.5 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 526.88 | n/a | 167.5 | 170.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.2 | 76.18 | 75.00 | 39.0 | 48.6 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 35.9 |
| _P99_ | 36.5ms |
| _P95_ | 36.5ms |
| _P50_ | 36.2ms |
| _Tx validation time p50 (ms)_ | 13.3 |
| _End-to-end TPS_ | 816.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 54.45 /s |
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
| _Avg. Confirmation Time (ms)_ | 5.7 |
| _P99_ | 8.0ms |
| _P95_ | 7.2ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 174.19 tx/s |
| _Sustained TPS_ | 173.48 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 174.19 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 38.3 |
| _P99_ | 39.1ms |
| _P95_ | 39.1ms |
| _P50_ | 38.7ms |
| _Tx validation time p50 (ms)_ | 12.4 |
| _End-to-end TPS_ | 763.12 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 50.87 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.8 |
| _P99_ | 9.5ms |
| _P95_ | 8.9ms |
| _P50_ | 6.5ms |
| _Tx validation time p50 (ms)_ | 2.1 |
| _End-to-end TPS_ | 146.12 tx/s |
| _Sustained TPS_ | 147.01 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 146.12 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 47.5 |
| _P99_ | 48.8ms |
| _P95_ | 48.8ms |
| _P50_ | 48.2ms |
| _Tx validation time p50 (ms)_ | 12.7 |
| _End-to-end TPS_ | 612.27 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 40.82 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.5 |
| _P99_ | 14.1ms |
| _P95_ | 9.2ms |
| _P50_ | 6.1ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 151.33 tx/s |
| _Sustained TPS_ | 148.12 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 151.33 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 73.1 |
| _P99_ | 74.6ms |
| _P95_ | 74.5ms |
| _P50_ | 73.6ms |
| _Tx validation time p50 (ms)_ | 26.4 |
| _End-to-end TPS_ | 802.04 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.73 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.5 |
| _P99_ | 31.9ms |
| _P95_ | 22.6ms |
| _P50_ | 16.6ms |
| _Tx validation time p50 (ms)_ | 4.8 |
| _End-to-end TPS_ | 112.91 tx/s |
| _Sustained TPS_ | 110.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 112.91 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 104.6 |
| _P99_ | 106.7ms |
| _P95_ | 106.6ms |
| _P50_ | 105.4ms |
| _Tx validation time p50 (ms)_ | 36.1 |
| _End-to-end TPS_ | 561.68 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.72 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.7 |
| _P99_ | 39.4ms |
| _P95_ | 33.5ms |
| _P50_ | 22.9ms |
| _Tx validation time p50 (ms)_ | 6.5 |
| _End-to-end TPS_ | 83.20 tx/s |
| _Sustained TPS_ | 81.25 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 83.20 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 96.7 |
| _P99_ | 99.0ms |
| _P95_ | 98.9ms |
| _P50_ | 97.2ms |
| _Tx validation time p50 (ms)_ | 30.7 |
| _End-to-end TPS_ | 604.84 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.16 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.7 |
| _P99_ | 36.7ms |
| _P95_ | 30.6ms |
| _P50_ | 22.3ms |
| _Tx validation time p50 (ms)_ | 7.5 |
| _End-to-end TPS_ | 86.58 tx/s |
| _Sustained TPS_ | 83.81 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 86.58 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 164.9 |
| _P99_ | 167.7ms |
| _P95_ | 167.6ms |
| _P50_ | 166.1ms |
| _Tx validation time p50 (ms)_ | 73.0 |
| _End-to-end TPS_ | 534.66 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.88 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 32.9 |
| _P99_ | 46.6ms |
| _P95_ | 42.0ms |
| _P50_ | 32.6ms |
| _Tx validation time p50 (ms)_ | 9.0 |
| _End-to-end TPS_ | 90.25 tx/s |
| _Sustained TPS_ | 87.38 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 61.17 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 179.4 |
| _P99_ | 182.6ms |
| _P95_ | 182.5ms |
| _P50_ | 180.7ms |
| _Tx validation time p50 (ms)_ | 66.8 |
| _End-to-end TPS_ | 490.23 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 10.89 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 39.0 |
| _P99_ | 53.6ms |
| _P95_ | 47.5ms |
| _P50_ | 38.6ms |
| _Tx validation time p50 (ms)_ | 11.8 |
| _End-to-end TPS_ | 75.30 tx/s |
| _Sustained TPS_ | 74.07 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 51.04 /s |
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
| _Avg. Confirmation Time (ms)_ | 167.5 |
| _P99_ | 170.3ms |
| _P95_ | 170.2ms |
| _P50_ | 168.6ms |
| _Tx validation time p50 (ms)_ | 55.2 |
| _End-to-end TPS_ | 526.88 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.71 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 39.0 |
| _P99_ | 51.1ms |
| _P95_ | 48.6ms |
| _P50_ | 38.0ms |
| _Tx validation time p50 (ms)_ | 10.7 |
| _End-to-end TPS_ | 76.18 tx/s |
| _Sustained TPS_ | 75.00 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 51.63 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
