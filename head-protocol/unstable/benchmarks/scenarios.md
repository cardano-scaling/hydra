--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 18:38:18.55876467 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 841.76 | n/a | 34.9 | 35.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 184.91 | 183.83 | 5.3 | 6.2 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 717.62 | n/a | 40.8 | 41.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 144.34 | 143.71 | 6.9 | 9.5 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 836.85 | n/a | 35.1 | 35.6 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 164.94 | 168.72 | 6.0 | 8.3 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 707.22 | n/a | 83.4 | 84.0 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 120.54 | 121.96 | 16.3 | 20.3 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 605.91 | n/a | 97.0 | 98.0 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 96.06 | 94.89 | 20.6 | 25.4 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 806.61 | n/a | 72.5 | 74.1 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 97.66 | 94.68 | 20.3 | 26.2 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 623.36 | n/a | 138.9 | 142.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 104.99 | 102.86 | 28.3 | 34.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 640.29 | n/a | 135.4 | 140.2 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 84.34 | 84.49 | 35.3 | 42.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 562.77 | n/a | 156.8 | 158.9 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 84.18 | 82.42 | 35.2 | 42.0 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.9 |
| _P99_ | 35.4ms |
| _P95_ | 35.4ms |
| _P50_ | 35.2ms |
| _Tx validation time p50 (ms)_ | 13.0 |
| _End-to-end TPS_ | 841.76 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.12 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.3 |
| _P99_ | 6.5ms |
| _P95_ | 6.2ms |
| _P50_ | 5.1ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 184.91 tx/s |
| _Sustained TPS_ | 183.83 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 184.91 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 40.8 |
| _P99_ | 41.7ms |
| _P95_ | 41.6ms |
| _P50_ | 41.2ms |
| _Tx validation time p50 (ms)_ | 17.7 |
| _End-to-end TPS_ | 717.62 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 47.84 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.9 |
| _P99_ | 14.9ms |
| _P95_ | 9.5ms |
| _P50_ | 6.3ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 144.34 tx/s |
| _Sustained TPS_ | 143.71 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 144.34 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 35.1 |
| _P99_ | 35.7ms |
| _P95_ | 35.6ms |
| _P50_ | 35.3ms |
| _Tx validation time p50 (ms)_ | 13.6 |
| _End-to-end TPS_ | 836.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 55.79 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.0 |
| _P99_ | 8.9ms |
| _P95_ | 8.3ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 164.94 tx/s |
| _Sustained TPS_ | 168.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 164.94 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 83.4 |
| _P99_ | 84.4ms |
| _P95_ | 84.0ms |
| _P50_ | 83.7ms |
| _Tx validation time p50 (ms)_ | 29.1 |
| _End-to-end TPS_ | 707.22 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.57 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.3 |
| _P99_ | 21.1ms |
| _P95_ | 20.3ms |
| _P50_ | 16.0ms |
| _Tx validation time p50 (ms)_ | 5.6 |
| _End-to-end TPS_ | 120.54 tx/s |
| _Sustained TPS_ | 121.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 120.54 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 97.0 |
| _P99_ | 98.5ms |
| _P95_ | 98.0ms |
| _P50_ | 97.4ms |
| _Tx validation time p50 (ms)_ | 32.1 |
| _End-to-end TPS_ | 605.91 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.20 /s |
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
| _Avg. Confirmation Time (ms)_ | 20.6 |
| _P99_ | 30.8ms |
| _P95_ | 25.4ms |
| _P50_ | 20.5ms |
| _Tx validation time p50 (ms)_ | 7.5 |
| _End-to-end TPS_ | 96.06 tx/s |
| _Sustained TPS_ | 94.89 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 96.06 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 72.5 |
| _P99_ | 74.2ms |
| _P95_ | 74.1ms |
| _P50_ | 72.9ms |
| _Tx validation time p50 (ms)_ | 27.0 |
| _End-to-end TPS_ | 806.61 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.89 /s |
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
| _Avg. Confirmation Time (ms)_ | 20.3 |
| _P99_ | 30.8ms |
| _P95_ | 26.2ms |
| _P50_ | 20.3ms |
| _Tx validation time p50 (ms)_ | 6.7 |
| _End-to-end TPS_ | 97.66 tx/s |
| _Sustained TPS_ | 94.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 97.66 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 138.9 |
| _P99_ | 142.6ms |
| _P95_ | 142.3ms |
| _P50_ | 140.7ms |
| _Tx validation time p50 (ms)_ | 65.5 |
| _End-to-end TPS_ | 623.36 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.85 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.3 |
| _P99_ | 37.5ms |
| _P95_ | 34.4ms |
| _P50_ | 27.5ms |
| _Tx validation time p50 (ms)_ | 7.3 |
| _End-to-end TPS_ | 104.99 tx/s |
| _Sustained TPS_ | 102.86 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 70.00 /s |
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
| _Avg. Confirmation Time (ms)_ | 135.4 |
| _P99_ | 140.3ms |
| _P95_ | 140.2ms |
| _P50_ | 135.1ms |
| _Tx validation time p50 (ms)_ | 56.2 |
| _End-to-end TPS_ | 640.29 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.23 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 35.3 |
| _P99_ | 42.8ms |
| _P95_ | 42.2ms |
| _P50_ | 34.9ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 84.34 tx/s |
| _Sustained TPS_ | 84.49 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 56.23 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 156.8 |
| _P99_ | 159.0ms |
| _P95_ | 158.9ms |
| _P50_ | 158.1ms |
| _Tx validation time p50 (ms)_ | 52.6 |
| _End-to-end TPS_ | 562.77 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.51 /s |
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
| _Avg. Confirmation Time (ms)_ | 35.2 |
| _P99_ | 45.6ms |
| _P95_ | 42.0ms |
| _P50_ | 35.4ms |
| _Tx validation time p50 (ms)_ | 9.5 |
| _End-to-end TPS_ | 84.18 tx/s |
| _Sustained TPS_ | 82.42 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 57.05 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
