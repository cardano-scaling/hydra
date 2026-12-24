--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-24 13:49:10.275265683 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 979.32 | n/a | 30.0 | 30.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 162.66 | 185.14 | 6.1 | 12.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 831.08 | n/a | 35.2 | 36.0 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 187.50 | 187.73 | 5.3 | 6.2 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1011.97 | n/a | 29.0 | 29.4 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 142.15 | 190.58 | 7.0 | 6.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 402.79 | n/a | 147.6 | 148.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 142.80 | 142.56 | 13.8 | 17.3 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 868.01 | n/a | 67.4 | 68.3 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 113.81 | 116.40 | 17.4 | 28.8 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 771.94 | n/a | 76.4 | 77.0 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 95.06 | 89.73 | 20.8 | 52.8 |
| Nodes=3, Constant, fire and forget | 90 | 0.3 | 334.55 | n/a | 222.1 | 267.4 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 118.54 | 120.89 | 25.1 | 31.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 497.06 | n/a | 178.3 | 180.3 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 86.14 | 83.80 | 34.6 | 54.9 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 656.00 | n/a | 133.4 | 136.5 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.9 | 96.91 | 94.75 | 30.6 | 39.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 30.0 |
| _P99_ | 30.4ms |
| _P95_ | 30.4ms |
| _P50_ | 30.2ms |
| _Tx validation time p50 (ms)_ | 11.7 |
| _End-to-end TPS_ | 979.32 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 65.29 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.1 |
| _P99_ | 27.0ms |
| _P95_ | 12.3ms |
| _P50_ | 4.5ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 162.66 tx/s |
| _Sustained TPS_ | 185.14 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 162.66 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 35.2 |
| _P99_ | 36.0ms |
| _P95_ | 36.0ms |
| _P50_ | 35.7ms |
| _Tx validation time p50 (ms)_ | 11.0 |
| _End-to-end TPS_ | 831.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 55.41 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.3 |
| _P99_ | 7.0ms |
| _P95_ | 6.2ms |
| _P50_ | 5.1ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 187.50 tx/s |
| _Sustained TPS_ | 187.73 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 187.50 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.0 |
| _P99_ | 29.5ms |
| _P95_ | 29.4ms |
| _P50_ | 29.2ms |
| _Tx validation time p50 (ms)_ | 12.2 |
| _End-to-end TPS_ | 1011.97 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 67.46 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.4 |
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
| _P99_ | 45.3ms |
| _P95_ | 6.8ms |
| _P50_ | 4.9ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 142.15 tx/s |
| _Sustained TPS_ | 190.58 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 142.15 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 147.6 |
| _P99_ | 148.7ms |
| _P95_ | 148.6ms |
| _P50_ | 147.9ms |
| _Tx validation time p50 (ms)_ | 113.8 |
| _End-to-end TPS_ | 402.79 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.43 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.8 |
| _P99_ | 24.7ms |
| _P95_ | 17.3ms |
| _P50_ | 13.4ms |
| _Tx validation time p50 (ms)_ | 4.0 |
| _End-to-end TPS_ | 142.80 tx/s |
| _Sustained TPS_ | 142.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 142.80 /s |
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
| _Avg. Confirmation Time (ms)_ | 67.4 |
| _P99_ | 68.7ms |
| _P95_ | 68.3ms |
| _P50_ | 67.8ms |
| _Tx validation time p50 (ms)_ | 26.1 |
| _End-to-end TPS_ | 868.01 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 28.93 /s |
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
| _Avg. Confirmation Time (ms)_ | 17.4 |
| _P99_ | 38.5ms |
| _P95_ | 28.8ms |
| _P50_ | 15.9ms |
| _Tx validation time p50 (ms)_ | 5.5 |
| _End-to-end TPS_ | 113.81 tx/s |
| _Sustained TPS_ | 116.40 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 113.81 /s |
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
| _Avg. Confirmation Time (ms)_ | 76.4 |
| _P99_ | 77.0ms |
| _P95_ | 77.0ms |
| _P50_ | 76.7ms |
| _Tx validation time p50 (ms)_ | 24.8 |
| _End-to-end TPS_ | 771.94 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.73 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.8 |
| _P99_ | 93.6ms |
| _P95_ | 52.8ms |
| _P50_ | 16.9ms |
| _Tx validation time p50 (ms)_ | 5.6 |
| _End-to-end TPS_ | 95.06 tx/s |
| _Sustained TPS_ | 89.73 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 95.06 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 222.1 |
| _P99_ | 267.6ms |
| _P95_ | 267.4ms |
| _P50_ | 264.9ms |
| _Tx validation time p50 (ms)_ | 52.3 |
| _End-to-end TPS_ | 334.55 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 7.43 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 25.1 |
| _P99_ | 35.3ms |
| _P95_ | 31.8ms |
| _P50_ | 24.3ms |
| _Tx validation time p50 (ms)_ | 6.4 |
| _End-to-end TPS_ | 118.54 tx/s |
| _Sustained TPS_ | 120.89 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 79.02 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 178.3 |
| _P99_ | 180.4ms |
| _P95_ | 180.3ms |
| _P50_ | 179.4ms |
| _Tx validation time p50 (ms)_ | 48.4 |
| _End-to-end TPS_ | 497.06 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.05 /s |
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
| _Avg. Confirmation Time (ms)_ | 34.6 |
| _P99_ | 69.7ms |
| _P95_ | 54.9ms |
| _P50_ | 33.7ms |
| _Tx validation time p50 (ms)_ | 8.8 |
| _End-to-end TPS_ | 86.14 tx/s |
| _Sustained TPS_ | 83.80 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 57.42 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 176.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 133.4 |
| _P99_ | 136.5ms |
| _P95_ | 136.5ms |
| _P50_ | 136.1ms |
| _Tx validation time p50 (ms)_ | 54.1 |
| _End-to-end TPS_ | 656.00 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.58 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.6 |
| _P99_ | 42.9ms |
| _P95_ | 39.2ms |
| _P50_ | 30.7ms |
| _Tx validation time p50 (ms)_ | 9.1 |
| _End-to-end TPS_ | 96.91 tx/s |
| _Sustained TPS_ | 94.75 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 65.68 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 180.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
