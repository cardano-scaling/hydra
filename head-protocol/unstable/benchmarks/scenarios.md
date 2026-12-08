--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-08 13:25:58.736531889 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1112.86 | n/a | 26.3 | 26.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 171.59 | 172.29 | 5.8 | 10.1 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 743.13 | n/a | 39.4 | 40.3 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.6 | 46.97 | 77.70 | 21.2 | 130.2 |
| Nodes=1, Mixed, fire and forget | 30 | 0.2 | 198.17 | n/a | 150.7 | 151.2 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.3 | 106.28 | 120.34 | 9.3 | 39.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 887.84 | n/a | 65.9 | 67.4 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 123.40 | 121.99 | 15.8 | 29.6 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 691.30 | n/a | 85.5 | 86.1 |
| Nodes=2, Growing, wait for tx valid | 60 | 1.5 | 41.06 | 41.69 | 48.5 | 295.3 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 423.50 | n/a | 139.9 | 140.8 |
| Nodes=2, Mixed, wait for tx valid | 60 | 1.2 | 48.12 | 42.39 | 41.4 | 131.4 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 682.86 | n/a | 129.3 | 130.6 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.7 | 54.36 | 54.61 | 55.0 | 238.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 494.59 | n/a | 179.1 | 181.7 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.3 | 68.42 | 79.92 | 43.3 | 84.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 604.19 | n/a | 146.1 | 148.4 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.3 | 71.90 | 65.61 | 41.5 | 154.7 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 26.3 |
| _P99_ | 26.8ms |
| _P95_ | 26.8ms |
| _P50_ | 26.5ms |
| _Tx validation time p50 (ms)_ | 10.9 |
| _End-to-end TPS_ | 1112.86 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 74.19 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.8 |
| _P99_ | 25.4ms |
| _P95_ | 10.1ms |
| _P50_ | 4.4ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 171.59 tx/s |
| _Sustained TPS_ | 172.29 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 171.59 /s |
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
| _Avg. Confirmation Time (ms)_ | 39.4 |
| _P99_ | 40.3ms |
| _P95_ | 40.3ms |
| _P50_ | 40.0ms |
| _Tx validation time p50 (ms)_ | 11.1 |
| _End-to-end TPS_ | 743.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 49.54 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.2 |
| _P99_ | 155.4ms |
| _P95_ | 130.2ms |
| _P50_ | 6.0ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 46.97 tx/s |
| _Sustained TPS_ | 77.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 46.97 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 150.7 |
| _P99_ | 151.2ms |
| _P95_ | 151.2ms |
| _P50_ | 151.0ms |
| _Tx validation time p50 (ms)_ | 120.4 |
| _End-to-end TPS_ | 198.17 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.21 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 9.3 |
| _P99_ | 62.0ms |
| _P95_ | 39.4ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 106.28 tx/s |
| _Sustained TPS_ | 120.34 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 106.28 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 65.9 |
| _P99_ | 67.4ms |
| _P95_ | 67.4ms |
| _P50_ | 66.2ms |
| _Tx validation time p50 (ms)_ | 21.9 |
| _End-to-end TPS_ | 887.84 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 29.59 /s |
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
| _Avg. Confirmation Time (ms)_ | 15.8 |
| _P99_ | 35.5ms |
| _P95_ | 29.6ms |
| _P50_ | 13.2ms |
| _Tx validation time p50 (ms)_ | 4.2 |
| _End-to-end TPS_ | 123.40 tx/s |
| _Sustained TPS_ | 121.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 123.40 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 85.5 |
| _P99_ | 86.2ms |
| _P95_ | 86.1ms |
| _P50_ | 85.8ms |
| _Tx validation time p50 (ms)_ | 38.7 |
| _End-to-end TPS_ | 691.30 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.04 /s |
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
| _Avg. Confirmation Time (ms)_ | 48.5 |
| _P99_ | 362.8ms |
| _P95_ | 295.3ms |
| _P50_ | 17.2ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 41.06 tx/s |
| _Sustained TPS_ | 41.69 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 41.06 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 139.9 |
| _P99_ | 141.2ms |
| _P95_ | 140.8ms |
| _P50_ | 140.3ms |
| _Tx validation time p50 (ms)_ | 75.6 |
| _End-to-end TPS_ | 423.50 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.12 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 41.4 |
| _P99_ | 433.4ms |
| _P95_ | 131.4ms |
| _P50_ | 18.1ms |
| _Tx validation time p50 (ms)_ | 4.8 |
| _End-to-end TPS_ | 48.12 tx/s |
| _Sustained TPS_ | 42.39 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 48.12 /s |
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
| _Avg. Confirmation Time (ms)_ | 129.3 |
| _P99_ | 130.9ms |
| _P95_ | 130.6ms |
| _P50_ | 130.0ms |
| _Tx validation time p50 (ms)_ | 61.4 |
| _End-to-end TPS_ | 682.86 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.17 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 55.0 |
| _P99_ | 275.6ms |
| _P95_ | 238.8ms |
| _P50_ | 23.3ms |
| _Tx validation time p50 (ms)_ | 6.5 |
| _End-to-end TPS_ | 54.36 tx/s |
| _Sustained TPS_ | 54.61 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 36.24 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 179.1 |
| _P99_ | 181.8ms |
| _P95_ | 181.7ms |
| _P50_ | 178.7ms |
| _Tx validation time p50 (ms)_ | 84.1 |
| _End-to-end TPS_ | 494.59 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 10.99 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 43.3 |
| _P99_ | 214.8ms |
| _P95_ | 84.2ms |
| _P50_ | 32.4ms |
| _Tx validation time p50 (ms)_ | 8.4 |
| _End-to-end TPS_ | 68.42 tx/s |
| _Sustained TPS_ | 79.92 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 46.37 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 146.1 |
| _P99_ | 148.5ms |
| _P95_ | 148.4ms |
| _P50_ | 147.2ms |
| _Tx validation time p50 (ms)_ | 77.6 |
| _End-to-end TPS_ | 604.19 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.43 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 41.5 |
| _P99_ | 313.4ms |
| _P95_ | 154.7ms |
| _P50_ | 27.4ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 71.90 tx/s |
| _Sustained TPS_ | 65.61 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 48.73 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
