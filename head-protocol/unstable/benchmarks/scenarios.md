--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-14 14:18:05.624627021 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1384.58 | n/a | 21.2 | 21.6 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 248.84 | 261.52 | 4.0 | 5.8 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 665.06 | n/a | 44.6 | 44.9 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 199.85 | 199.28 | 5.0 | 6.7 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1455.14 | n/a | 20.0 | 20.4 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 202.57 | 201.68 | 4.9 | 8.0 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 1157.86 | n/a | 50.8 | 51.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 168.85 | 172.49 | 11.7 | 17.0 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 881.39 | n/a | 66.9 | 68.0 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 113.92 | 111.09 | 17.3 | 29.4 |
| Nodes=2, Mixed, fire and forget | 60 | 0.0 | 1228.20 | n/a | 47.3 | 48.0 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 111.41 | 110.44 | 17.6 | 26.9 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 814.08 | n/a | 108.1 | 110.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 107.03 | 108.23 | 27.2 | 33.2 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 780.24 | n/a | 112.9 | 113.8 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 90.02 | 91.26 | 32.7 | 44.3 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 872.79 | n/a | 100.8 | 102.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 93.08 | 90.28 | 31.8 | 40.3 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 21.2 |
| _P99_ | 21.6ms |
| _P95_ | 21.6ms |
| _P50_ | 21.3ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 1384.58 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 92.31 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.0 |
| _P99_ | 7.8ms |
| _P95_ | 5.8ms |
| _P50_ | 3.6ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 248.84 tx/s |
| _Sustained TPS_ | 261.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 248.84 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 44.6 |
| _P99_ | 44.9ms |
| _P95_ | 44.9ms |
| _P50_ | 44.7ms |
| _Tx validation time p50 (ms)_ | 30.4 |
| _End-to-end TPS_ | 665.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 44.34 /s |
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
| _Avg. Confirmation Time (ms)_ | 5.0 |
| _P99_ | 11.1ms |
| _P95_ | 6.7ms |
| _P50_ | 4.5ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 199.85 tx/s |
| _Sustained TPS_ | 199.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 199.85 /s |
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
| _Avg. Confirmation Time (ms)_ | 20.0 |
| _P99_ | 20.4ms |
| _P95_ | 20.4ms |
| _P50_ | 20.2ms |
| _Tx validation time p50 (ms)_ | 7.8 |
| _End-to-end TPS_ | 1455.14 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 97.01 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.9 |
| _P99_ | 11.1ms |
| _P95_ | 8.0ms |
| _P50_ | 4.2ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 202.57 tx/s |
| _Sustained TPS_ | 201.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 202.57 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 50.8 |
| _P99_ | 51.7ms |
| _P95_ | 51.6ms |
| _P50_ | 51.0ms |
| _Tx validation time p50 (ms)_ | 17.6 |
| _End-to-end TPS_ | 1157.86 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 38.60 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 11.7 |
| _P99_ | 25.1ms |
| _P95_ | 17.0ms |
| _P50_ | 10.7ms |
| _Tx validation time p50 (ms)_ | 2.9 |
| _End-to-end TPS_ | 168.85 tx/s |
| _Sustained TPS_ | 172.49 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 168.85 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 66.9 |
| _P99_ | 68.0ms |
| _P95_ | 68.0ms |
| _P50_ | 67.2ms |
| _Tx validation time p50 (ms)_ | 19.3 |
| _End-to-end TPS_ | 881.39 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 29.38 /s |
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
| _Avg. Confirmation Time (ms)_ | 17.3 |
| _P99_ | 32.3ms |
| _P95_ | 29.4ms |
| _P50_ | 15.7ms |
| _Tx validation time p50 (ms)_ | 4.6 |
| _End-to-end TPS_ | 113.92 tx/s |
| _Sustained TPS_ | 111.09 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 113.92 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 47.3 |
| _P99_ | 48.4ms |
| _P95_ | 48.0ms |
| _P50_ | 47.5ms |
| _Tx validation time p50 (ms)_ | 19.1 |
| _End-to-end TPS_ | 1228.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 40.94 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.6 |
| _P99_ | 31.7ms |
| _P95_ | 26.9ms |
| _P50_ | 16.6ms |
| _Tx validation time p50 (ms)_ | 5.1 |
| _End-to-end TPS_ | 111.41 tx/s |
| _Sustained TPS_ | 110.44 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 111.41 /s |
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
| _Avg. Confirmation Time (ms)_ | 108.1 |
| _P99_ | 110.3ms |
| _P95_ | 110.3ms |
| _P50_ | 108.3ms |
| _Tx validation time p50 (ms)_ | 42.5 |
| _End-to-end TPS_ | 814.08 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.09 /s |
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
| _Avg. Confirmation Time (ms)_ | 27.2 |
| _P99_ | 36.5ms |
| _P95_ | 33.2ms |
| _P50_ | 26.8ms |
| _Tx validation time p50 (ms)_ | 7.1 |
| _End-to-end TPS_ | 107.03 tx/s |
| _Sustained TPS_ | 108.23 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 73.74 /s |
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
| _Avg. Confirmation Time (ms)_ | 112.9 |
| _P99_ | 113.9ms |
| _P95_ | 113.8ms |
| _P50_ | 113.5ms |
| _Tx validation time p50 (ms)_ | 33.7 |
| _End-to-end TPS_ | 780.24 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 17.34 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 32.7 |
| _P99_ | 46.4ms |
| _P95_ | 44.3ms |
| _P50_ | 31.8ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 90.02 tx/s |
| _Sustained TPS_ | 91.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 61.01 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 178.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 100.8 |
| _P99_ | 102.1ms |
| _P95_ | 102.1ms |
| _P50_ | 101.7ms |
| _Tx validation time p50 (ms)_ | 30.2 |
| _End-to-end TPS_ | 872.79 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.40 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 31.8 |
| _P99_ | 42.0ms |
| _P95_ | 40.3ms |
| _P50_ | 31.5ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 93.08 tx/s |
| _Sustained TPS_ | 90.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 63.09 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
