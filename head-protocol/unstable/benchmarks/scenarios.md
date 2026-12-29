--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-29 11:46:03.464931611 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 947.91 | n/a | 30.8 | 31.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 193.14 | 193.05 | 5.1 | 6.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 808.08 | n/a | 36.1 | 36.9 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 159.66 | 158.97 | 6.2 | 7.5 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 871.08 | n/a | 33.4 | 34.2 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 167.03 | 162.72 | 5.9 | 7.7 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 829.88 | n/a | 70.0 | 72.1 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 120.84 | 118.28 | 16.4 | 21.7 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 684.16 | n/a | 85.6 | 87.4 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 92.40 | 90.90 | 21.4 | 29.9 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 765.57 | n/a | 76.6 | 78.1 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 96.42 | 93.09 | 20.6 | 28.2 |
| Nodes=3, Constant, fire and forget | 90 | 0.2 | 596.74 | n/a | 146.7 | 150.5 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 101.99 | 102.56 | 28.9 | 34.2 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 514.71 | n/a | 169.6 | 173.3 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.2 | 78.22 | 77.14 | 37.6 | 47.7 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 579.74 | n/a | 152.1 | 154.6 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 86.20 | 84.51 | 34.3 | 43.9 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 30.8 |
| _P99_ | 31.4ms |
| _P95_ | 31.4ms |
| _P50_ | 31.0ms |
| _Tx validation time p50 (ms)_ | 10.8 |
| _End-to-end TPS_ | 947.91 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 63.19 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.1 |
| _P99_ | 6.8ms |
| _P95_ | 6.3ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 193.14 tx/s |
| _Sustained TPS_ | 193.05 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 193.14 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.8 |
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
| _P95_ | 36.9ms |
| _P50_ | 36.4ms |
| _Tx validation time p50 (ms)_ | 12.0 |
| _End-to-end TPS_ | 808.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 53.87 /s |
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
| _Avg. Confirmation Time (ms)_ | 6.2 |
| _P99_ | 7.8ms |
| _P95_ | 7.5ms |
| _P50_ | 6.0ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 159.66 tx/s |
| _Sustained TPS_ | 158.97 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 159.66 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.4 |
| _P99_ | 34.3ms |
| _P95_ | 34.2ms |
| _P50_ | 33.6ms |
| _Tx validation time p50 (ms)_ | 17.0 |
| _End-to-end TPS_ | 871.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 58.07 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.9 |
| _P99_ | 8.4ms |
| _P95_ | 7.7ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 167.03 tx/s |
| _Sustained TPS_ | 162.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 167.03 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 70.0 |
| _P99_ | 72.2ms |
| _P95_ | 72.1ms |
| _P50_ | 70.4ms |
| _Tx validation time p50 (ms)_ | 29.1 |
| _End-to-end TPS_ | 829.88 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.66 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.4 |
| _P99_ | 24.0ms |
| _P95_ | 21.7ms |
| _P50_ | 15.4ms |
| _Tx validation time p50 (ms)_ | 4.5 |
| _End-to-end TPS_ | 120.84 tx/s |
| _Sustained TPS_ | 118.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 120.84 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 85.6 |
| _P99_ | 87.5ms |
| _P95_ | 87.4ms |
| _P50_ | 86.1ms |
| _Tx validation time p50 (ms)_ | 30.5 |
| _End-to-end TPS_ | 684.16 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.81 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.4 |
| _P99_ | 32.6ms |
| _P95_ | 29.9ms |
| _P50_ | 20.7ms |
| _Tx validation time p50 (ms)_ | 5.7 |
| _End-to-end TPS_ | 92.40 tx/s |
| _Sustained TPS_ | 90.90 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 92.40 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 76.6 |
| _P99_ | 78.2ms |
| _P95_ | 78.1ms |
| _P50_ | 77.0ms |
| _Tx validation time p50 (ms)_ | 26.9 |
| _End-to-end TPS_ | 765.57 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.52 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.6 |
| _P99_ | 29.5ms |
| _P95_ | 28.2ms |
| _P50_ | 19.8ms |
| _Tx validation time p50 (ms)_ | 6.1 |
| _End-to-end TPS_ | 96.42 tx/s |
| _Sustained TPS_ | 93.09 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 96.42 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 146.7 |
| _P99_ | 150.7ms |
| _P95_ | 150.5ms |
| _P50_ | 146.7ms |
| _Tx validation time p50 (ms)_ | 54.0 |
| _End-to-end TPS_ | 596.74 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.26 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.9 |
| _P99_ | 37.4ms |
| _P95_ | 34.2ms |
| _P50_ | 28.4ms |
| _Tx validation time p50 (ms)_ | 9.1 |
| _End-to-end TPS_ | 101.99 tx/s |
| _Sustained TPS_ | 102.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 69.12 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 169.6 |
| _P99_ | 174.2ms |
| _P95_ | 173.3ms |
| _P50_ | 171.6ms |
| _Tx validation time p50 (ms)_ | 74.2 |
| _End-to-end TPS_ | 514.71 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.44 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 177.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 37.6 |
| _P99_ | 51.6ms |
| _P95_ | 47.7ms |
| _P50_ | 37.4ms |
| _Tx validation time p50 (ms)_ | 10.9 |
| _End-to-end TPS_ | 78.22 tx/s |
| _Sustained TPS_ | 77.14 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 53.01 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 176.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 152.1 |
| _P99_ | 154.7ms |
| _P95_ | 154.6ms |
| _P50_ | 152.6ms |
| _Tx validation time p50 (ms)_ | 51.7 |
| _End-to-end TPS_ | 579.74 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.88 /s |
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
| _Avg. Confirmation Time (ms)_ | 34.3 |
| _P99_ | 50.0ms |
| _P95_ | 43.9ms |
| _P50_ | 34.6ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 86.20 tx/s |
| _Sustained TPS_ | 84.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 58.42 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
