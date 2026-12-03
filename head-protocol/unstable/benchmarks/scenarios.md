--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-03 10:00:54.45753814 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.1 | 229.85 | n/a | 129.8 | 130.3 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 181.04 | 178.71 | 5.4 | 6.8 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 888.47 | n/a | 33.0 | 33.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 157.96 | 160.45 | 6.2 | 8.0 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 917.21 | n/a | 32.0 | 32.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 145.10 | 139.84 | 6.8 | 9.3 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 849.60 | n/a | 68.9 | 69.8 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 109.39 | 102.40 | 18.1 | 33.3 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 818.19 | n/a | 71.9 | 72.5 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 97.83 | 96.08 | 20.2 | 31.7 |
| Nodes=2, Mixed, fire and forget | 60 | 0.4 | 149.86 | n/a | 344.6 | 400.1 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 82.64 | 76.42 | 24.0 | 67.4 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 714.91 | n/a | 122.2 | 124.0 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.0 | 86.08 | 85.37 | 34.2 | 69.7 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 616.17 | n/a | 142.4 | 145.8 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 85.75 | 84.32 | 34.7 | 48.8 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 617.05 | n/a | 142.8 | 144.9 |
| Nodes=3, Mixed, wait for tx valid | 90 | 2.6 | 34.67 | 29.52 | 85.9 | 225.8 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 129.8 |
| _P99_ | 130.3ms |
| _P95_ | 130.3ms |
| _P50_ | 130.0ms |
| _Tx validation time p50 (ms)_ | 111.3 |
| _End-to-end TPS_ | 229.85 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.32 /s |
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
| _Avg. Confirmation Time (ms)_ | 5.4 |
| _P99_ | 16.1ms |
| _P95_ | 6.8ms |
| _P50_ | 4.8ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 181.04 tx/s |
| _Sustained TPS_ | 178.71 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 181.04 /s |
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
| _Avg. Confirmation Time (ms)_ | 33.0 |
| _P99_ | 33.6ms |
| _P95_ | 33.6ms |
| _P50_ | 33.3ms |
| _Tx validation time p50 (ms)_ | 17.0 |
| _End-to-end TPS_ | 888.47 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 59.23 /s |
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
| _Avg. Confirmation Time (ms)_ | 6.2 |
| _P99_ | 9.1ms |
| _P95_ | 8.0ms |
| _P50_ | 5.9ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 157.96 tx/s |
| _Sustained TPS_ | 160.45 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 157.96 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 32.0 |
| _P99_ | 32.5ms |
| _P95_ | 32.5ms |
| _P50_ | 32.3ms |
| _Tx validation time p50 (ms)_ | 12.5 |
| _End-to-end TPS_ | 917.21 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 61.15 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.8 |
| _P99_ | 26.9ms |
| _P95_ | 9.3ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 145.10 tx/s |
| _Sustained TPS_ | 139.84 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 145.10 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 177.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 68.9 |
| _P99_ | 70.1ms |
| _P95_ | 69.8ms |
| _P50_ | 69.3ms |
| _Tx validation time p50 (ms)_ | 24.6 |
| _End-to-end TPS_ | 849.60 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 28.32 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 18.1 |
| _P99_ | 74.2ms |
| _P95_ | 33.3ms |
| _P50_ | 14.1ms |
| _Tx validation time p50 (ms)_ | 3.6 |
| _End-to-end TPS_ | 109.39 tx/s |
| _Sustained TPS_ | 102.40 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 109.39 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 71.9 |
| _P99_ | 72.5ms |
| _P95_ | 72.5ms |
| _P50_ | 72.2ms |
| _Tx validation time p50 (ms)_ | 26.4 |
| _End-to-end TPS_ | 818.19 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.27 /s |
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
| _Avg. Confirmation Time (ms)_ | 20.2 |
| _P99_ | 37.7ms |
| _P95_ | 31.7ms |
| _P50_ | 18.6ms |
| _Tx validation time p50 (ms)_ | 5.5 |
| _End-to-end TPS_ | 97.83 tx/s |
| _Sustained TPS_ | 96.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 97.83 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 344.6 |
| _P99_ | 400.2ms |
| _P95_ | 400.1ms |
| _P50_ | 294.3ms |
| _Tx validation time p50 (ms)_ | 72.8 |
| _End-to-end TPS_ | 149.86 tx/s |
| _Backlog drain time (s)_ | 0.4 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 5.00 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 24.0 |
| _P99_ | 91.4ms |
| _P95_ | 67.4ms |
| _P50_ | 19.2ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 82.64 tx/s |
| _Sustained TPS_ | 76.42 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 82.64 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 122.2 |
| _P99_ | 124.3ms |
| _P95_ | 124.0ms |
| _P50_ | 123.1ms |
| _Tx validation time p50 (ms)_ | 50.0 |
| _End-to-end TPS_ | 714.91 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.89 /s |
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
| _Avg. Confirmation Time (ms)_ | 34.2 |
| _P99_ | 76.5ms |
| _P95_ | 69.7ms |
| _P50_ | 27.3ms |
| _Tx validation time p50 (ms)_ | 6.6 |
| _End-to-end TPS_ | 86.08 tx/s |
| _Sustained TPS_ | 85.37 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 58.34 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 178.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 142.4 |
| _P99_ | 145.9ms |
| _P95_ | 145.8ms |
| _P50_ | 142.4ms |
| _Tx validation time p50 (ms)_ | 60.5 |
| _End-to-end TPS_ | 616.17 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.69 /s |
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
| _Avg. Confirmation Time (ms)_ | 34.7 |
| _P99_ | 52.7ms |
| _P95_ | 48.8ms |
| _P50_ | 33.6ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 85.75 tx/s |
| _Sustained TPS_ | 84.32 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 58.12 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 142.8 |
| _P99_ | 145.1ms |
| _P95_ | 144.9ms |
| _P50_ | 144.3ms |
| _Tx validation time p50 (ms)_ | 57.1 |
| _End-to-end TPS_ | 617.05 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.71 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 85.9 |
| _P99_ | 336.3ms |
| _P95_ | 225.8ms |
| _P50_ | 30.5ms |
| _Tx validation time p50 (ms)_ | 8.6 |
| _End-to-end TPS_ | 34.67 tx/s |
| _Sustained TPS_ | 29.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 23.50 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
