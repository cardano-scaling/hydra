--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 21:39:37.504319526 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.1 | 502.10 | n/a | 58.9 | 59.6 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.3 | 92.42 | 132.10 | 10.8 | 43.7 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1010.70 | n/a | 29.1 | 29.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.3 | 111.37 | 102.26 | 8.9 | 18.0 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1079.72 | n/a | 27.1 | 27.6 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 128.19 | 185.09 | 7.7 | 8.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 615.52 | n/a | 95.7 | 97.1 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.6 | 98.92 | 91.24 | 20.1 | 53.5 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 859.26 | n/a | 68.3 | 69.6 |
| Nodes=2, Growing, wait for tx valid | 60 | 2.1 | 28.76 | 40.56 | 69.1 | 304.3 |
| Nodes=2, Mixed, fire and forget | 60 | 0.2 | 398.61 | n/a | 149.2 | 150.3 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 108.95 | 103.09 | 18.2 | 28.0 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 660.74 | n/a | 133.7 | 135.9 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.3 | 68.96 | 67.60 | 43.3 | 144.6 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 678.23 | n/a | 129.3 | 132.0 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 88.78 | 86.01 | 33.5 | 50.4 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 756.75 | n/a | 116.2 | 118.4 |
| Nodes=3, Mixed, wait for tx valid | 90 | 2.4 | 37.06 | 35.53 | 80.5 | 252.9 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 58.9 |
| _P99_ | 59.6ms |
| _P95_ | 59.6ms |
| _P50_ | 59.3ms |
| _Tx validation time p50 (ms)_ | 34.9 |
| _End-to-end TPS_ | 502.10 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 33.47 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 10.8 |
| _P99_ | 86.2ms |
| _P95_ | 43.7ms |
| _P50_ | 4.6ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 92.42 tx/s |
| _Sustained TPS_ | 132.10 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 92.42 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.1 |
| _P99_ | 29.6ms |
| _P95_ | 29.6ms |
| _P50_ | 29.3ms |
| _Tx validation time p50 (ms)_ | 10.5 |
| _End-to-end TPS_ | 1010.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 67.38 /s |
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
| _Avg. Confirmation Time (ms)_ | 8.9 |
| _P99_ | 48.3ms |
| _P95_ | 18.0ms |
| _P50_ | 5.7ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 111.37 tx/s |
| _Sustained TPS_ | 102.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 111.37 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 27.1 |
| _P99_ | 27.6ms |
| _P95_ | 27.6ms |
| _P50_ | 27.3ms |
| _Tx validation time p50 (ms)_ | 9.9 |
| _End-to-end TPS_ | 1079.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 71.98 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 7.7 |
| _P99_ | 54.0ms |
| _P95_ | 8.8ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 128.19 tx/s |
| _Sustained TPS_ | 185.09 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 128.19 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 95.7 |
| _P99_ | 97.2ms |
| _P95_ | 97.1ms |
| _P50_ | 96.0ms |
| _Tx validation time p50 (ms)_ | 62.7 |
| _End-to-end TPS_ | 615.52 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.52 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.1 |
| _P99_ | 182.8ms |
| _P95_ | 53.5ms |
| _P50_ | 12.8ms |
| _Tx validation time p50 (ms)_ | 3.6 |
| _End-to-end TPS_ | 98.92 tx/s |
| _Sustained TPS_ | 91.24 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 98.92 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 68.3 |
| _P99_ | 69.7ms |
| _P95_ | 69.6ms |
| _P50_ | 68.5ms |
| _Tx validation time p50 (ms)_ | 22.1 |
| _End-to-end TPS_ | 859.26 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 28.64 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 69.1 |
| _P99_ | 390.1ms |
| _P95_ | 304.3ms |
| _P50_ | 23.6ms |
| _Tx validation time p50 (ms)_ | 5.0 |
| _End-to-end TPS_ | 28.76 tx/s |
| _Sustained TPS_ | 40.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 28.76 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 149.2 |
| _P99_ | 150.4ms |
| _P95_ | 150.3ms |
| _P50_ | 149.4ms |
| _Tx validation time p50 (ms)_ | 27.7 |
| _End-to-end TPS_ | 398.61 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.29 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 18.2 |
| _P99_ | 28.6ms |
| _P95_ | 28.0ms |
| _P50_ | 16.8ms |
| _Tx validation time p50 (ms)_ | 4.6 |
| _End-to-end TPS_ | 108.95 tx/s |
| _Sustained TPS_ | 103.09 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 108.95 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 133.7 |
| _P99_ | 136.0ms |
| _P95_ | 135.9ms |
| _P50_ | 133.9ms |
| _Tx validation time p50 (ms)_ | 40.9 |
| _End-to-end TPS_ | 660.74 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.68 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 43.3 |
| _P99_ | 183.6ms |
| _P95_ | 144.6ms |
| _P50_ | 24.8ms |
| _Tx validation time p50 (ms)_ | 6.2 |
| _End-to-end TPS_ | 68.96 tx/s |
| _Sustained TPS_ | 67.60 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 45.97 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 129.3 |
| _P99_ | 132.0ms |
| _P95_ | 132.0ms |
| _P50_ | 131.0ms |
| _Tx validation time p50 (ms)_ | 70.5 |
| _End-to-end TPS_ | 678.23 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.07 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 175.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 33.5 |
| _P99_ | 94.8ms |
| _P95_ | 50.4ms |
| _P50_ | 30.8ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 88.78 tx/s |
| _Sustained TPS_ | 86.01 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 59.19 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 116.2 |
| _P99_ | 118.5ms |
| _P95_ | 118.4ms |
| _P50_ | 117.0ms |
| _Tx validation time p50 (ms)_ | 42.3 |
| _End-to-end TPS_ | 756.75 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 16.82 /s |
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
| _Avg. Confirmation Time (ms)_ | 80.5 |
| _P99_ | 396.8ms |
| _P95_ | 252.9ms |
| _P50_ | 32.8ms |
| _Tx validation time p50 (ms)_ | 8.1 |
| _End-to-end TPS_ | 37.06 tx/s |
| _Sustained TPS_ | 35.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 25.12 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
