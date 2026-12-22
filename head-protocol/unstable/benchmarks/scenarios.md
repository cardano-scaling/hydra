--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 16:23:21.266604696 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.1 | 421.23 | n/a | 70.6 | 71.0 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.3 | 111.71 | 103.34 | 8.9 | 22.2 |
| Nodes=1, Growing, fire and forget | 30 | 0.2 | 156.15 | n/a | 191.5 | 191.9 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.7 | 41.74 | 35.32 | 23.9 | 160.5 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 974.23 | n/a | 30.1 | 30.6 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.3 | 111.76 | 130.25 | 8.8 | 21.0 |
| Nodes=2, Constant, fire and forget | 60 | 0.4 | 146.98 | n/a | 406.5 | 408.0 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.7 | 89.47 | 80.92 | 22.1 | 35.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 569.65 | n/a | 103.7 | 104.5 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 87.02 | 82.28 | 22.8 | 75.8 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 817.60 | n/a | 71.5 | 73.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.9 | 68.41 | 62.06 | 29.1 | 120.2 |
| Nodes=3, Constant, fire and forget | 90 | 0.4 | 245.62 | n/a | 362.7 | 365.4 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 94.82 | 91.70 | 31.2 | 54.3 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 634.68 | n/a | 137.6 | 141.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.3 | 69.89 | 85.37 | 42.2 | 67.5 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 714.12 | n/a | 123.1 | 125.3 |
| Nodes=3, Mixed, wait for tx valid | 90 | 2.3 | 38.90 | 36.29 | 76.6 | 208.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 70.6 |
| _P99_ | 71.0ms |
| _P95_ | 71.0ms |
| _P50_ | 70.8ms |
| _Tx validation time p50 (ms)_ | 55.1 |
| _End-to-end TPS_ | 421.23 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 28.08 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 8.9 |
| _P99_ | 65.1ms |
| _P95_ | 22.2ms |
| _P50_ | 4.4ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 111.71 tx/s |
| _Sustained TPS_ | 103.34 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 111.71 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 191.5 |
| _P99_ | 192.0ms |
| _P95_ | 191.9ms |
| _P50_ | 191.7ms |
| _Tx validation time p50 (ms)_ | 140.7 |
| _End-to-end TPS_ | 156.15 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 10.41 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.9 |
| _P99_ | 193.4ms |
| _P95_ | 160.5ms |
| _P50_ | 5.8ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 41.74 tx/s |
| _Sustained TPS_ | 35.32 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 41.74 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 30.1 |
| _P99_ | 30.6ms |
| _P95_ | 30.6ms |
| _P50_ | 30.4ms |
| _Tx validation time p50 (ms)_ | 12.8 |
| _End-to-end TPS_ | 974.23 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 64.95 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 8.8 |
| _P99_ | 33.1ms |
| _P95_ | 21.0ms |
| _P50_ | 5.5ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 111.76 tx/s |
| _Sustained TPS_ | 130.25 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 111.76 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 406.5 |
| _P99_ | 408.0ms |
| _P95_ | 408.0ms |
| _P50_ | 406.7ms |
| _Tx validation time p50 (ms)_ | 172.5 |
| _End-to-end TPS_ | 146.98 tx/s |
| _Backlog drain time (s)_ | 0.4 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 4.90 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.1 |
| _P99_ | 227.7ms |
| _P95_ | 35.8ms |
| _P50_ | 13.3ms |
| _Tx validation time p50 (ms)_ | 3.5 |
| _End-to-end TPS_ | 89.47 tx/s |
| _Sustained TPS_ | 80.92 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 89.47 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 103.7 |
| _P99_ | 104.6ms |
| _P95_ | 104.5ms |
| _P50_ | 104.2ms |
| _Tx validation time p50 (ms)_ | 40.4 |
| _End-to-end TPS_ | 569.65 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.99 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.8 |
| _P99_ | 99.3ms |
| _P95_ | 75.8ms |
| _P50_ | 17.5ms |
| _Tx validation time p50 (ms)_ | 5.4 |
| _End-to-end TPS_ | 87.02 tx/s |
| _Sustained TPS_ | 82.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 87.02 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 71.5 |
| _P99_ | 73.2ms |
| _P95_ | 73.2ms |
| _P50_ | 71.8ms |
| _Tx validation time p50 (ms)_ | 22.8 |
| _End-to-end TPS_ | 817.60 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.25 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 29.1 |
| _P99_ | 131.4ms |
| _P95_ | 120.2ms |
| _P50_ | 18.0ms |
| _Tx validation time p50 (ms)_ | 4.8 |
| _End-to-end TPS_ | 68.41 tx/s |
| _Sustained TPS_ | 62.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 68.41 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 362.7 |
| _P99_ | 365.6ms |
| _P95_ | 365.4ms |
| _P50_ | 363.8ms |
| _Tx validation time p50 (ms)_ | 287.8 |
| _End-to-end TPS_ | 245.62 tx/s |
| _Backlog drain time (s)_ | 0.4 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 5.46 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 31.2 |
| _P99_ | 59.7ms |
| _P95_ | 54.3ms |
| _P50_ | 27.3ms |
| _Tx validation time p50 (ms)_ | 7.2 |
| _End-to-end TPS_ | 94.82 tx/s |
| _Sustained TPS_ | 91.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 64.27 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 137.6 |
| _P99_ | 141.6ms |
| _P95_ | 141.5ms |
| _P50_ | 137.3ms |
| _Tx validation time p50 (ms)_ | 43.4 |
| _End-to-end TPS_ | 634.68 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.10 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 42.2 |
| _P99_ | 276.6ms |
| _P95_ | 67.5ms |
| _P50_ | 32.6ms |
| _Tx validation time p50 (ms)_ | 9.3 |
| _End-to-end TPS_ | 69.89 tx/s |
| _Sustained TPS_ | 85.37 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 47.37 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 123.1 |
| _P99_ | 125.4ms |
| _P95_ | 125.3ms |
| _P50_ | 124.6ms |
| _Tx validation time p50 (ms)_ | 38.0 |
| _End-to-end TPS_ | 714.12 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.87 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 76.6 |
| _P99_ | 265.4ms |
| _P95_ | 208.2ms |
| _P50_ | 52.7ms |
| _Tx validation time p50 (ms)_ | 8.5 |
| _End-to-end TPS_ | 38.90 tx/s |
| _Sustained TPS_ | 36.29 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 26.37 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
