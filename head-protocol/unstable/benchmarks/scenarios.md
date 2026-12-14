--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-14 10:04:11.575624309 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1562.50 | n/a | 18.7 | 19.0 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 255.50 | 256.62 | 3.9 | 4.6 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 975.19 | n/a | 29.9 | 30.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 198.42 | 200.28 | 5.0 | 6.8 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 809.76 | n/a | 36.0 | 36.6 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 202.93 | 198.34 | 4.9 | 6.3 |
| Nodes=2, Constant, fire and forget | 60 | 0.0 | 1269.90 | n/a | 45.8 | 47.0 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 148.21 | 152.18 | 13.4 | 18.7 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 1136.56 | n/a | 51.4 | 52.2 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.8 | 73.37 | 67.64 | 27.1 | 78.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.0 | 1335.99 | n/a | 43.3 | 43.8 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 114.62 | 107.82 | 17.3 | 28.1 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 938.16 | n/a | 93.5 | 94.4 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 97.95 | 96.29 | 30.3 | 51.5 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 854.79 | n/a | 102.6 | 104.1 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 78.69 | 77.03 | 37.6 | 61.6 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 847.18 | n/a | 103.8 | 104.8 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.9 | 97.34 | 99.58 | 30.5 | 45.5 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 18.7 |
| _P99_ | 19.0ms |
| _P95_ | 19.0ms |
| _P50_ | 18.8ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 1562.50 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 104.17 /s |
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
| _Avg. Confirmation Time (ms)_ | 3.9 |
| _P99_ | 4.6ms |
| _P95_ | 4.6ms |
| _P50_ | 3.9ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 255.50 tx/s |
| _Sustained TPS_ | 256.62 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 255.50 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.9 |
| _P99_ | 30.6ms |
| _P95_ | 30.6ms |
| _P50_ | 30.3ms |
| _Tx validation time p50 (ms)_ | 8.1 |
| _End-to-end TPS_ | 975.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 65.01 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.0 |
| _P99_ | 8.1ms |
| _P95_ | 6.8ms |
| _P50_ | 4.6ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 198.42 tx/s |
| _Sustained TPS_ | 200.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 198.42 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 36.0 |
| _P99_ | 36.7ms |
| _P95_ | 36.6ms |
| _P50_ | 36.2ms |
| _Tx validation time p50 (ms)_ | 22.7 |
| _End-to-end TPS_ | 809.76 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 53.98 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 169.8 |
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
| _P99_ | 13.2ms |
| _P95_ | 6.3ms |
| _P50_ | 4.3ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 202.93 tx/s |
| _Sustained TPS_ | 198.34 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 202.93 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 45.8 |
| _P99_ | 47.1ms |
| _P95_ | 47.0ms |
| _P50_ | 46.0ms |
| _Tx validation time p50 (ms)_ | 17.0 |
| _End-to-end TPS_ | 1269.90 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 42.33 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.4 |
| _P99_ | 21.4ms |
| _P95_ | 18.7ms |
| _P50_ | 12.5ms |
| _Tx validation time p50 (ms)_ | 3.1 |
| _End-to-end TPS_ | 148.21 tx/s |
| _Sustained TPS_ | 152.18 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 148.21 /s |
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
| _Avg. Confirmation Time (ms)_ | 51.4 |
| _P99_ | 52.5ms |
| _P95_ | 52.2ms |
| _P50_ | 51.8ms |
| _Tx validation time p50 (ms)_ | 16.7 |
| _End-to-end TPS_ | 1136.56 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 37.89 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 27.1 |
| _P99_ | 84.9ms |
| _P95_ | 78.5ms |
| _P50_ | 17.7ms |
| _Tx validation time p50 (ms)_ | 4.7 |
| _End-to-end TPS_ | 73.37 tx/s |
| _Sustained TPS_ | 67.64 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 73.37 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 43.3 |
| _P99_ | 44.3ms |
| _P95_ | 43.8ms |
| _P50_ | 43.5ms |
| _Tx validation time p50 (ms)_ | 21.4 |
| _End-to-end TPS_ | 1335.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 44.53 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.3 |
| _P99_ | 44.8ms |
| _P95_ | 28.1ms |
| _P50_ | 16.2ms |
| _Tx validation time p50 (ms)_ | 5.4 |
| _End-to-end TPS_ | 114.62 tx/s |
| _Sustained TPS_ | 107.82 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 114.62 /s |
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
| _Avg. Confirmation Time (ms)_ | 93.5 |
| _P99_ | 94.6ms |
| _P95_ | 94.4ms |
| _P50_ | 94.0ms |
| _Tx validation time p50 (ms)_ | 38.0 |
| _End-to-end TPS_ | 938.16 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.85 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.3 |
| _P99_ | 66.8ms |
| _P95_ | 51.5ms |
| _P50_ | 28.3ms |
| _Tx validation time p50 (ms)_ | 6.6 |
| _End-to-end TPS_ | 97.95 tx/s |
| _Sustained TPS_ | 96.29 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 66.39 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 176.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 102.6 |
| _P99_ | 104.2ms |
| _P95_ | 104.1ms |
| _P50_ | 103.7ms |
| _Tx validation time p50 (ms)_ | 41.5 |
| _End-to-end TPS_ | 854.79 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.00 /s |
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
| _Avg. Confirmation Time (ms)_ | 37.6 |
| _P99_ | 119.1ms |
| _P95_ | 61.6ms |
| _P50_ | 33.5ms |
| _Tx validation time p50 (ms)_ | 8.4 |
| _End-to-end TPS_ | 78.69 tx/s |
| _Sustained TPS_ | 77.03 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 53.33 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 103.8 |
| _P99_ | 105.0ms |
| _P95_ | 104.8ms |
| _P50_ | 104.0ms |
| _Tx validation time p50 (ms)_ | 36.3 |
| _End-to-end TPS_ | 847.18 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.83 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.5 |
| _P99_ | 98.7ms |
| _P95_ | 45.5ms |
| _P50_ | 27.6ms |
| _Tx validation time p50 (ms)_ | 7.2 |
| _End-to-end TPS_ | 97.34 tx/s |
| _Sustained TPS_ | 99.58 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 65.97 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
