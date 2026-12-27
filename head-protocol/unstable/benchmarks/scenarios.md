--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-27 17:02:07.170798211 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1143.06 | n/a | 25.8 | 26.1 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 189.80 | 190.99 | 5.2 | 6.0 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1002.08 | n/a | 29.3 | 29.7 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 148.89 | 148.96 | 6.7 | 8.4 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 789.20 | n/a | 37.4 | 37.8 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 158.84 | 161.06 | 6.2 | 8.3 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 955.85 | n/a | 61.3 | 62.0 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 144.26 | 142.35 | 13.7 | 19.0 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 944.42 | n/a | 61.1 | 63.4 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 113.19 | 109.87 | 17.5 | 23.9 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1044.24 | n/a | 56.2 | 57.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 132.37 | 133.82 | 15.0 | 22.3 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 908.17 | n/a | 97.0 | 98.2 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.6 | 147.66 | 144.46 | 20.2 | 25.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 915.80 | n/a | 95.7 | 96.9 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 113.36 | 113.70 | 25.9 | 31.7 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 943.87 | n/a | 92.2 | 94.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.7 | 124.90 | 121.35 | 23.7 | 29.7 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 25.8 |
| _P99_ | 26.2ms |
| _P95_ | 26.1ms |
| _P50_ | 26.0ms |
| _Tx validation time p50 (ms)_ | 9.6 |
| _End-to-end TPS_ | 1143.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 76.20 /s |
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
| _Avg. Confirmation Time (ms)_ | 5.2 |
| _P99_ | 7.3ms |
| _P95_ | 6.0ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 189.80 tx/s |
| _Sustained TPS_ | 190.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 189.80 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.3 |
| _P99_ | 29.7ms |
| _P95_ | 29.7ms |
| _P50_ | 29.6ms |
| _Tx validation time p50 (ms)_ | 10.1 |
| _End-to-end TPS_ | 1002.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 66.81 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.7 |
| _P99_ | 13.2ms |
| _P95_ | 8.4ms |
| _P50_ | 6.2ms |
| _Tx validation time p50 (ms)_ | 2.1 |
| _End-to-end TPS_ | 148.89 tx/s |
| _Sustained TPS_ | 148.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 148.89 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 37.4 |
| _P99_ | 37.8ms |
| _P95_ | 37.8ms |
| _P50_ | 37.6ms |
| _Tx validation time p50 (ms)_ | 9.5 |
| _End-to-end TPS_ | 789.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 52.61 /s |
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
| _Avg. Confirmation Time (ms)_ | 6.2 |
| _P99_ | 9.6ms |
| _P95_ | 8.3ms |
| _P50_ | 5.9ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 158.84 tx/s |
| _Sustained TPS_ | 161.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 158.84 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 177.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 61.3 |
| _P99_ | 62.0ms |
| _P95_ | 62.0ms |
| _P50_ | 61.6ms |
| _Tx validation time p50 (ms)_ | 22.6 |
| _End-to-end TPS_ | 955.85 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 31.86 /s |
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
| _Avg. Confirmation Time (ms)_ | 13.7 |
| _P99_ | 41.5ms |
| _P95_ | 19.0ms |
| _P50_ | 12.2ms |
| _Tx validation time p50 (ms)_ | 4.4 |
| _End-to-end TPS_ | 144.26 tx/s |
| _Sustained TPS_ | 142.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 144.26 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 61.1 |
| _P99_ | 63.4ms |
| _P95_ | 63.4ms |
| _P50_ | 60.0ms |
| _Tx validation time p50 (ms)_ | 16.5 |
| _End-to-end TPS_ | 944.42 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 31.48 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.5 |
| _P99_ | 28.5ms |
| _P95_ | 23.9ms |
| _P50_ | 17.2ms |
| _Tx validation time p50 (ms)_ | 4.7 |
| _End-to-end TPS_ | 113.19 tx/s |
| _Sustained TPS_ | 109.87 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 113.19 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 56.2 |
| _P99_ | 57.3ms |
| _P95_ | 57.2ms |
| _P50_ | 56.5ms |
| _Tx validation time p50 (ms)_ | 22.3 |
| _End-to-end TPS_ | 1044.24 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.81 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 15.0 |
| _P99_ | 24.2ms |
| _P95_ | 22.3ms |
| _P50_ | 14.3ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 132.37 tx/s |
| _Sustained TPS_ | 133.82 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 132.37 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 97.0 |
| _P99_ | 98.3ms |
| _P95_ | 98.2ms |
| _P50_ | 97.6ms |
| _Tx validation time p50 (ms)_ | 35.8 |
| _End-to-end TPS_ | 908.17 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.18 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.2 |
| _P99_ | 29.6ms |
| _P95_ | 25.4ms |
| _P50_ | 20.3ms |
| _Tx validation time p50 (ms)_ | 5.2 |
| _End-to-end TPS_ | 147.66 tx/s |
| _Sustained TPS_ | 144.46 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 98.44 /s |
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
| _Avg. Confirmation Time (ms)_ | 95.7 |
| _P99_ | 97.1ms |
| _P95_ | 96.9ms |
| _P50_ | 96.3ms |
| _Tx validation time p50 (ms)_ | 31.2 |
| _End-to-end TPS_ | 915.80 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.35 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 25.9 |
| _P99_ | 35.0ms |
| _P95_ | 31.7ms |
| _P50_ | 25.4ms |
| _Tx validation time p50 (ms)_ | 7.5 |
| _End-to-end TPS_ | 113.36 tx/s |
| _Sustained TPS_ | 113.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 76.83 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 181.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 92.2 |
| _P99_ | 94.2ms |
| _P95_ | 94.1ms |
| _P50_ | 93.0ms |
| _Tx validation time p50 (ms)_ | 31.1 |
| _End-to-end TPS_ | 943.87 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.97 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.7 |
| _P99_ | 36.7ms |
| _P95_ | 29.7ms |
| _P50_ | 23.1ms |
| _Tx validation time p50 (ms)_ | 6.7 |
| _End-to-end TPS_ | 124.90 tx/s |
| _Sustained TPS_ | 121.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 84.66 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
