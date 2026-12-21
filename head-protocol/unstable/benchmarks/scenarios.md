--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-21 09:16:58.476013275 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1021.49 | n/a | 28.3 | 28.9 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 183.85 | 176.70 | 5.4 | 10.4 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1101.85 | n/a | 26.6 | 27.0 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 169.30 | 174.15 | 5.8 | 7.2 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1165.11 | n/a | 25.1 | 25.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 210.69 | 208.66 | 4.7 | 5.6 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 1194.51 | n/a | 48.5 | 49.2 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 137.46 | 138.44 | 14.4 | 19.7 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 995.22 | n/a | 57.9 | 60.1 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 104.67 | 112.56 | 18.9 | 26.9 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1071.55 | n/a | 54.4 | 55.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 117.25 | 113.92 | 16.9 | 22.5 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 957.41 | n/a | 91.7 | 93.5 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 119.17 | 119.52 | 24.7 | 32.1 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 810.17 | n/a | 108.5 | 110.4 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.9 | 94.93 | 102.27 | 30.6 | 41.1 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 875.97 | n/a | 100.2 | 102.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.8 | 112.13 | 107.72 | 26.5 | 33.7 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 28.3 |
| _P99_ | 28.9ms |
| _P95_ | 28.9ms |
| _P50_ | 28.5ms |
| _Tx validation time p50 (ms)_ | 16.8 |
| _End-to-end TPS_ | 1021.49 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 68.10 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.4 |
| _P99_ | 16.1ms |
| _P95_ | 10.4ms |
| _P50_ | 4.4ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 183.85 tx/s |
| _Sustained TPS_ | 176.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 183.85 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 26.6 |
| _P99_ | 27.1ms |
| _P95_ | 27.0ms |
| _P50_ | 26.8ms |
| _Tx validation time p50 (ms)_ | 9.6 |
| _End-to-end TPS_ | 1101.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 73.46 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.8 |
| _P99_ | 8.2ms |
| _P95_ | 7.2ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 169.30 tx/s |
| _Sustained TPS_ | 174.15 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 169.30 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 25.1 |
| _P99_ | 25.5ms |
| _P95_ | 25.5ms |
| _P50_ | 25.3ms |
| _Tx validation time p50 (ms)_ | 8.9 |
| _End-to-end TPS_ | 1165.11 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 77.67 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.7 |
| _P99_ | 6.1ms |
| _P95_ | 5.6ms |
| _P50_ | 4.6ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 210.69 tx/s |
| _Sustained TPS_ | 208.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 210.69 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 48.5 |
| _P99_ | 49.9ms |
| _P95_ | 49.2ms |
| _P50_ | 48.7ms |
| _Tx validation time p50 (ms)_ | 19.6 |
| _End-to-end TPS_ | 1194.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 39.82 /s |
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
| _Avg. Confirmation Time (ms)_ | 14.4 |
| _P99_ | 24.9ms |
| _P95_ | 19.7ms |
| _P50_ | 13.3ms |
| _Tx validation time p50 (ms)_ | 4.3 |
| _End-to-end TPS_ | 137.46 tx/s |
| _Sustained TPS_ | 138.44 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 137.46 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 57.9 |
| _P99_ | 60.1ms |
| _P95_ | 60.1ms |
| _P50_ | 57.4ms |
| _Tx validation time p50 (ms)_ | 24.9 |
| _End-to-end TPS_ | 995.22 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 33.17 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 18.9 |
| _P99_ | 69.9ms |
| _P95_ | 26.9ms |
| _P50_ | 17.0ms |
| _Tx validation time p50 (ms)_ | 5.8 |
| _End-to-end TPS_ | 104.67 tx/s |
| _Sustained TPS_ | 112.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 104.67 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 54.4 |
| _P99_ | 55.5ms |
| _P95_ | 55.2ms |
| _P50_ | 54.7ms |
| _Tx validation time p50 (ms)_ | 19.2 |
| _End-to-end TPS_ | 1071.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 35.72 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.9 |
| _P99_ | 28.4ms |
| _P95_ | 22.5ms |
| _P50_ | 16.6ms |
| _Tx validation time p50 (ms)_ | 5.4 |
| _End-to-end TPS_ | 117.25 tx/s |
| _Sustained TPS_ | 113.92 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 117.25 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 91.7 |
| _P99_ | 93.6ms |
| _P95_ | 93.5ms |
| _P50_ | 91.5ms |
| _Tx validation time p50 (ms)_ | 39.7 |
| _End-to-end TPS_ | 957.41 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.28 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 24.7 |
| _P99_ | 34.1ms |
| _P95_ | 32.1ms |
| _P50_ | 24.3ms |
| _Tx validation time p50 (ms)_ | 7.0 |
| _End-to-end TPS_ | 119.17 tx/s |
| _Sustained TPS_ | 119.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 82.10 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 108.5 |
| _P99_ | 110.4ms |
| _P95_ | 110.4ms |
| _P50_ | 108.7ms |
| _Tx validation time p50 (ms)_ | 37.3 |
| _End-to-end TPS_ | 810.17 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.00 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.6 |
| _P99_ | 71.0ms |
| _P95_ | 41.1ms |
| _P50_ | 29.5ms |
| _Tx validation time p50 (ms)_ | 8.8 |
| _End-to-end TPS_ | 94.93 tx/s |
| _Sustained TPS_ | 102.27 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 64.34 /s |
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
| _Avg. Confirmation Time (ms)_ | 100.2 |
| _P99_ | 102.3ms |
| _P95_ | 102.2ms |
| _P50_ | 101.6ms |
| _Tx validation time p50 (ms)_ | 37.6 |
| _End-to-end TPS_ | 875.97 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.47 /s |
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
| _Avg. Confirmation Time (ms)_ | 26.5 |
| _P99_ | 42.6ms |
| _P95_ | 33.7ms |
| _P50_ | 26.3ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 112.13 tx/s |
| _Sustained TPS_ | 107.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 76.00 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
