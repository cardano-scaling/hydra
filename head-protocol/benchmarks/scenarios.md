--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-04 16:12:10.464469265 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 675.88 | n/a | 43.3 | 44.1 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 187.40 | 189.42 | 5.3 | 6.4 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 748.17 | n/a | 39.2 | 40.0 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 160.88 | 159.66 | 6.2 | 7.2 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 903.86 | n/a | 32.1 | 32.9 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 168.92 | 168.20 | 5.9 | 8.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 727.64 | n/a | 80.6 | 82.2 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 118.46 | 119.53 | 16.7 | 22.3 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 672.78 | n/a | 87.1 | 88.9 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 89.01 | 86.07 | 22.0 | 31.6 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 665.19 | n/a | 87.9 | 90.0 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 94.92 | 92.56 | 20.9 | 27.4 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 620.85 | n/a | 141.1 | 143.8 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 98.33 | 99.72 | 29.9 | 37.3 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 527.08 | n/a | 167.0 | 169.0 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 81.37 | 82.96 | 36.1 | 44.8 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 567.21 | n/a | 155.2 | 157.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 86.11 | 83.40 | 34.6 | 43.4 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 43.3 |
| _P99_ | 44.2ms |
| _P95_ | 44.1ms |
| _P50_ | 43.8ms |
| _Tx validation time p50 (ms)_ | 14.0 |
| _End-to-end TPS_ | 675.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 45.06 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.3 |
| _P99_ | 10.2ms |
| _P95_ | 6.4ms |
| _P50_ | 4.9ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 187.40 tx/s |
| _Sustained TPS_ | 189.42 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 187.40 /s |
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
| _Avg. Confirmation Time (ms)_ | 39.2 |
| _P99_ | 40.0ms |
| _P95_ | 40.0ms |
| _P50_ | 39.5ms |
| _Tx validation time p50 (ms)_ | 11.2 |
| _End-to-end TPS_ | 748.17 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 49.88 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.2 |
| _P99_ | 7.9ms |
| _P95_ | 7.2ms |
| _P50_ | 6.0ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 160.88 tx/s |
| _Sustained TPS_ | 159.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 160.88 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 32.1 |
| _P99_ | 33.0ms |
| _P95_ | 32.9ms |
| _P50_ | 32.4ms |
| _Tx validation time p50 (ms)_ | 10.8 |
| _End-to-end TPS_ | 903.86 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 60.26 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.2 |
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
| _P99_ | 8.9ms |
| _P95_ | 8.4ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 168.92 tx/s |
| _Sustained TPS_ | 168.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 168.92 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 80.6 |
| _P99_ | 82.3ms |
| _P95_ | 82.2ms |
| _P50_ | 81.0ms |
| _Tx validation time p50 (ms)_ | 26.3 |
| _End-to-end TPS_ | 727.64 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.25 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.7 |
| _P99_ | 25.6ms |
| _P95_ | 22.3ms |
| _P50_ | 16.4ms |
| _Tx validation time p50 (ms)_ | 5.2 |
| _End-to-end TPS_ | 118.46 tx/s |
| _Sustained TPS_ | 119.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 118.46 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 87.1 |
| _P99_ | 89.0ms |
| _P95_ | 88.9ms |
| _P50_ | 87.5ms |
| _Tx validation time p50 (ms)_ | 37.3 |
| _End-to-end TPS_ | 672.78 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.43 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.0 |
| _P99_ | 35.1ms |
| _P95_ | 31.6ms |
| _P50_ | 22.0ms |
| _Tx validation time p50 (ms)_ | 6.8 |
| _End-to-end TPS_ | 89.01 tx/s |
| _Sustained TPS_ | 86.07 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 89.01 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 87.9 |
| _P99_ | 90.1ms |
| _P95_ | 90.0ms |
| _P50_ | 88.2ms |
| _Tx validation time p50 (ms)_ | 30.4 |
| _End-to-end TPS_ | 665.19 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.17 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.9 |
| _P99_ | 35.7ms |
| _P95_ | 27.4ms |
| _P50_ | 20.0ms |
| _Tx validation time p50 (ms)_ | 5.0 |
| _End-to-end TPS_ | 94.92 tx/s |
| _Sustained TPS_ | 92.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 94.92 /s |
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
| _Avg. Confirmation Time (ms)_ | 141.1 |
| _P99_ | 144.0ms |
| _P95_ | 143.8ms |
| _P50_ | 141.5ms |
| _Tx validation time p50 (ms)_ | 54.1 |
| _End-to-end TPS_ | 620.85 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.80 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 29.9 |
| _P99_ | 45.7ms |
| _P95_ | 37.3ms |
| _P50_ | 29.4ms |
| _Tx validation time p50 (ms)_ | 8.6 |
| _End-to-end TPS_ | 98.33 tx/s |
| _Sustained TPS_ | 99.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 67.74 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 167.0 |
| _P99_ | 169.3ms |
| _P95_ | 169.0ms |
| _P50_ | 168.1ms |
| _Tx validation time p50 (ms)_ | 56.3 |
| _End-to-end TPS_ | 527.08 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.71 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 36.1 |
| _P99_ | 47.6ms |
| _P95_ | 44.8ms |
| _P50_ | 35.8ms |
| _Tx validation time p50 (ms)_ | 10.4 |
| _End-to-end TPS_ | 81.37 tx/s |
| _Sustained TPS_ | 82.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 55.15 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 178.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 155.2 |
| _P99_ | 157.4ms |
| _P95_ | 157.2ms |
| _P50_ | 155.7ms |
| _Tx validation time p50 (ms)_ | 64.1 |
| _End-to-end TPS_ | 567.21 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.60 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.6 |
| _P99_ | 46.4ms |
| _P95_ | 43.4ms |
| _P50_ | 34.2ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 86.11 tx/s |
| _Sustained TPS_ | 83.40 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 57.40 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
