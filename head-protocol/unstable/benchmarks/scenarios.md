--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-02 12:05:00.261024833 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 887.27 | n/a | 33.1 | 33.6 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 195.35 | 194.85 | 5.1 | 6.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 771.82 | n/a | 37.9 | 38.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 161.99 | 160.99 | 6.1 | 7.9 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 852.88 | n/a | 34.4 | 34.9 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 174.55 | 173.96 | 5.7 | 7.1 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 809.65 | n/a | 71.9 | 73.8 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 131.80 | 131.28 | 15.0 | 18.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 719.84 | n/a | 81.2 | 83.1 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 95.63 | 96.53 | 20.7 | 26.4 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 769.71 | n/a | 75.4 | 77.7 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 99.42 | 94.71 | 20.0 | 26.3 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 660.88 | n/a | 132.3 | 135.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 105.26 | 104.98 | 28.0 | 35.2 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 589.34 | n/a | 149.2 | 152.1 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 83.05 | 83.80 | 35.5 | 44.9 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 640.89 | n/a | 135.3 | 139.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 88.70 | 87.09 | 33.6 | 41.3 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.1 |
| _P99_ | 33.6ms |
| _P95_ | 33.6ms |
| _P50_ | 33.3ms |
| _Tx validation time p50 (ms)_ | 11.5 |
| _End-to-end TPS_ | 887.27 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 59.15 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.1 |
| _P99_ | 8.2ms |
| _P95_ | 6.3ms |
| _P50_ | 4.9ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 195.35 tx/s |
| _Sustained TPS_ | 194.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 195.35 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 37.9 |
| _P99_ | 38.7ms |
| _P95_ | 38.6ms |
| _P50_ | 38.1ms |
| _Tx validation time p50 (ms)_ | 15.2 |
| _End-to-end TPS_ | 771.82 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 51.45 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.1 |
| _P99_ | 8.8ms |
| _P95_ | 7.9ms |
| _P50_ | 5.9ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 161.99 tx/s |
| _Sustained TPS_ | 160.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 161.99 /s |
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
| _Avg. Confirmation Time (ms)_ | 34.4 |
| _P99_ | 35.0ms |
| _P95_ | 34.9ms |
| _P50_ | 34.6ms |
| _Tx validation time p50 (ms)_ | 13.3 |
| _End-to-end TPS_ | 852.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.86 /s |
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
| _Avg. Confirmation Time (ms)_ | 5.7 |
| _P99_ | 8.2ms |
| _P95_ | 7.1ms |
| _P50_ | 5.5ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 174.55 tx/s |
| _Sustained TPS_ | 173.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 174.55 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 71.9 |
| _P99_ | 73.9ms |
| _P95_ | 73.8ms |
| _P50_ | 72.2ms |
| _Tx validation time p50 (ms)_ | 27.0 |
| _End-to-end TPS_ | 809.65 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.99 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 170.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 15.0 |
| _P99_ | 19.4ms |
| _P95_ | 18.8ms |
| _P50_ | 14.5ms |
| _Tx validation time p50 (ms)_ | 4.5 |
| _End-to-end TPS_ | 131.80 tx/s |
| _Sustained TPS_ | 131.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 131.80 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 81.2 |
| _P99_ | 83.2ms |
| _P95_ | 83.1ms |
| _P50_ | 81.5ms |
| _Tx validation time p50 (ms)_ | 31.7 |
| _End-to-end TPS_ | 719.84 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.99 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.7 |
| _P99_ | 28.9ms |
| _P95_ | 26.4ms |
| _P50_ | 20.5ms |
| _Tx validation time p50 (ms)_ | 6.7 |
| _End-to-end TPS_ | 95.63 tx/s |
| _Sustained TPS_ | 96.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 95.63 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 75.4 |
| _P99_ | 77.8ms |
| _P95_ | 77.7ms |
| _P50_ | 76.1ms |
| _Tx validation time p50 (ms)_ | 25.3 |
| _End-to-end TPS_ | 769.71 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.66 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 170.9 |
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
| _P99_ | 26.9ms |
| _P95_ | 26.3ms |
| _P50_ | 19.4ms |
| _Tx validation time p50 (ms)_ | 7.1 |
| _End-to-end TPS_ | 99.42 tx/s |
| _Sustained TPS_ | 94.71 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 99.42 /s |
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
| _Avg. Confirmation Time (ms)_ | 132.3 |
| _P99_ | 135.4ms |
| _P95_ | 135.3ms |
| _P50_ | 133.3ms |
| _Tx validation time p50 (ms)_ | 56.6 |
| _End-to-end TPS_ | 660.88 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.69 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.0 |
| _P99_ | 38.3ms |
| _P95_ | 35.2ms |
| _P50_ | 27.9ms |
| _Tx validation time p50 (ms)_ | 8.3 |
| _End-to-end TPS_ | 105.26 tx/s |
| _Sustained TPS_ | 104.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 72.51 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 149.2 |
| _P99_ | 152.3ms |
| _P95_ | 152.1ms |
| _P50_ | 150.7ms |
| _Tx validation time p50 (ms)_ | 54.5 |
| _End-to-end TPS_ | 589.34 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.10 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 35.5 |
| _P99_ | 46.6ms |
| _P95_ | 44.9ms |
| _P50_ | 35.4ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 83.05 tx/s |
| _Sustained TPS_ | 83.80 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 56.29 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 135.3 |
| _P99_ | 139.4ms |
| _P95_ | 139.1ms |
| _P50_ | 137.7ms |
| _Tx validation time p50 (ms)_ | 56.0 |
| _End-to-end TPS_ | 640.89 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.24 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 33.6 |
| _P99_ | 43.3ms |
| _P95_ | 41.3ms |
| _P50_ | 33.2ms |
| _Tx validation time p50 (ms)_ | 8.8 |
| _End-to-end TPS_ | 88.70 tx/s |
| _Sustained TPS_ | 87.09 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 59.14 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
