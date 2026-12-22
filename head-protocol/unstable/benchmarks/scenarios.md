--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 15:06:51.318272209 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1584.60 | n/a | 18.5 | 18.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 254.73 | 259.87 | 3.9 | 5.1 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1269.88 | n/a | 23.1 | 23.4 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.1 | 202.59 | 201.07 | 4.9 | 7.1 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1012.28 | n/a | 29.2 | 29.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 237.37 | 236.30 | 4.2 | 5.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.0 | 1204.19 | n/a | 48.8 | 49.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 162.13 | 159.99 | 12.2 | 18.5 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 967.23 | n/a | 60.5 | 61.1 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 131.91 | 131.41 | 15.0 | 20.1 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1028.67 | n/a | 57.0 | 57.4 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 127.79 | 124.17 | 15.3 | 21.6 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 1052.78 | n/a | 83.6 | 85.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.6 | 147.66 | 148.88 | 20.0 | 27.0 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 801.29 | n/a | 109.9 | 111.3 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 111.18 | 111.64 | 26.5 | 32.6 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 1000.55 | n/a | 87.9 | 89.7 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.7 | 122.65 | 119.23 | 24.2 | 31.3 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 18.5 |
| _P99_ | 18.8ms |
| _P95_ | 18.8ms |
| _P50_ | 18.7ms |
| _Tx validation time p50 (ms)_ | 6.8 |
| _End-to-end TPS_ | 1584.60 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 105.64 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 3.9 |
| _P99_ | 5.5ms |
| _P95_ | 5.1ms |
| _P50_ | 3.7ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 254.73 tx/s |
| _Sustained TPS_ | 259.87 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 254.73 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 23.1 |
| _P99_ | 23.5ms |
| _P95_ | 23.4ms |
| _P50_ | 23.3ms |
| _Tx validation time p50 (ms)_ | 8.4 |
| _End-to-end TPS_ | 1269.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 84.66 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.9 |
| _P99_ | 11.1ms |
| _P95_ | 7.1ms |
| _P50_ | 4.3ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 202.59 tx/s |
| _Sustained TPS_ | 201.07 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 202.59 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.2 |
| _P99_ | 29.5ms |
| _P95_ | 29.5ms |
| _P50_ | 29.3ms |
| _Tx validation time p50 (ms)_ | 7.7 |
| _End-to-end TPS_ | 1012.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 67.49 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.2 |
| _P99_ | 5.7ms |
| _P95_ | 5.4ms |
| _P50_ | 4.0ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 237.37 tx/s |
| _Sustained TPS_ | 236.30 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 237.37 /s |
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
| _Avg. Confirmation Time (ms)_ | 48.8 |
| _P99_ | 49.7ms |
| _P95_ | 49.6ms |
| _P50_ | 49.0ms |
| _Tx validation time p50 (ms)_ | 17.0 |
| _End-to-end TPS_ | 1204.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 40.14 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 12.2 |
| _P99_ | 20.7ms |
| _P95_ | 18.5ms |
| _P50_ | 11.5ms |
| _Tx validation time p50 (ms)_ | 3.1 |
| _End-to-end TPS_ | 162.13 tx/s |
| _Sustained TPS_ | 159.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 162.13 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 60.5 |
| _P99_ | 61.5ms |
| _P95_ | 61.1ms |
| _P50_ | 60.8ms |
| _Tx validation time p50 (ms)_ | 20.1 |
| _End-to-end TPS_ | 967.23 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 32.24 /s |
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
| _Avg. Confirmation Time (ms)_ | 15.0 |
| _P99_ | 25.0ms |
| _P95_ | 20.1ms |
| _P50_ | 14.7ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 131.91 tx/s |
| _Sustained TPS_ | 131.41 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 131.91 /s |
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
| _Avg. Confirmation Time (ms)_ | 57.0 |
| _P99_ | 57.5ms |
| _P95_ | 57.4ms |
| _P50_ | 57.3ms |
| _Tx validation time p50 (ms)_ | 18.4 |
| _End-to-end TPS_ | 1028.67 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.29 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 15.3 |
| _P99_ | 24.4ms |
| _P95_ | 21.6ms |
| _P50_ | 14.4ms |
| _Tx validation time p50 (ms)_ | 4.7 |
| _End-to-end TPS_ | 127.79 tx/s |
| _Sustained TPS_ | 124.17 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 127.79 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 83.6 |
| _P99_ | 85.3ms |
| _P95_ | 85.3ms |
| _P50_ | 83.2ms |
| _Tx validation time p50 (ms)_ | 46.0 |
| _End-to-end TPS_ | 1052.78 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.40 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 175.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.0 |
| _P99_ | 29.6ms |
| _P95_ | 27.0ms |
| _P50_ | 19.9ms |
| _Tx validation time p50 (ms)_ | 5.9 |
| _End-to-end TPS_ | 147.66 tx/s |
| _Sustained TPS_ | 148.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 100.08 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 109.9 |
| _P99_ | 111.5ms |
| _P95_ | 111.3ms |
| _P50_ | 109.9ms |
| _Tx validation time p50 (ms)_ | 33.6 |
| _End-to-end TPS_ | 801.29 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 17.81 /s |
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
| _Avg. Confirmation Time (ms)_ | 26.5 |
| _P99_ | 34.1ms |
| _P95_ | 32.6ms |
| _P50_ | 25.9ms |
| _Tx validation time p50 (ms)_ | 7.2 |
| _End-to-end TPS_ | 111.18 tx/s |
| _Sustained TPS_ | 111.64 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 75.35 /s |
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
| _Avg. Confirmation Time (ms)_ | 87.9 |
| _P99_ | 89.7ms |
| _P95_ | 89.7ms |
| _P50_ | 88.2ms |
| _Tx validation time p50 (ms)_ | 35.7 |
| _End-to-end TPS_ | 1000.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.23 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 24.2 |
| _P99_ | 33.2ms |
| _P95_ | 31.3ms |
| _P50_ | 24.1ms |
| _Tx validation time p50 (ms)_ | 6.5 |
| _End-to-end TPS_ | 122.65 tx/s |
| _Sustained TPS_ | 119.23 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 83.13 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
