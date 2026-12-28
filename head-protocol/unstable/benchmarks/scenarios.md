--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-28 13:22:27.829754259 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 847.65 | n/a | 34.7 | 35.2 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 157.98 | 169.73 | 6.2 | 7.9 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 724.69 | n/a | 40.7 | 41.2 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 143.77 | 149.08 | 6.9 | 9.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 983.96 | n/a | 29.8 | 30.2 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 158.64 | 157.13 | 6.2 | 7.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 783.32 | n/a | 75.3 | 76.4 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 133.44 | 134.52 | 14.8 | 19.1 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 760.11 | n/a | 77.2 | 78.1 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 81.60 | 76.16 | 24.3 | 54.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.3 | 217.78 | n/a | 274.1 | 274.7 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 107.98 | 104.35 | 18.3 | 21.1 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 648.31 | n/a | 135.9 | 138.1 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 114.82 | 114.97 | 25.9 | 35.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 759.42 | n/a | 116.3 | 117.7 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 91.62 | 92.44 | 32.2 | 40.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 584.38 | n/a | 151.1 | 152.9 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 92.31 | 89.91 | 32.0 | 39.8 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.7 |
| _P99_ | 35.2ms |
| _P95_ | 35.2ms |
| _P50_ | 35.0ms |
| _Tx validation time p50 (ms)_ | 17.3 |
| _End-to-end TPS_ | 847.65 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.51 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.2 |
| _P99_ | 13.2ms |
| _P95_ | 7.9ms |
| _P50_ | 5.6ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 157.98 tx/s |
| _Sustained TPS_ | 169.73 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 157.98 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 40.7 |
| _P99_ | 41.2ms |
| _P95_ | 41.2ms |
| _P50_ | 41.0ms |
| _Tx validation time p50 (ms)_ | 10.9 |
| _End-to-end TPS_ | 724.69 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 48.31 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.9 |
| _P99_ | 9.8ms |
| _P95_ | 9.6ms |
| _P50_ | 6.6ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 143.77 tx/s |
| _Sustained TPS_ | 149.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 143.77 /s |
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
| _Avg. Confirmation Time (ms)_ | 29.8 |
| _P99_ | 30.3ms |
| _P95_ | 30.2ms |
| _P50_ | 30.1ms |
| _Tx validation time p50 (ms)_ | 10.2 |
| _End-to-end TPS_ | 983.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 65.60 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.2 |
| _P99_ | 8.7ms |
| _P95_ | 7.4ms |
| _P50_ | 6.0ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 158.64 tx/s |
| _Sustained TPS_ | 157.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 158.64 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 75.3 |
| _P99_ | 76.5ms |
| _P95_ | 76.4ms |
| _P50_ | 75.8ms |
| _Tx validation time p50 (ms)_ | 25.9 |
| _End-to-end TPS_ | 783.32 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.11 /s |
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
| _Avg. Confirmation Time (ms)_ | 14.8 |
| _P99_ | 24.5ms |
| _P95_ | 19.1ms |
| _P50_ | 14.4ms |
| _Tx validation time p50 (ms)_ | 3.7 |
| _End-to-end TPS_ | 133.44 tx/s |
| _Sustained TPS_ | 134.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 133.44 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 77.2 |
| _P99_ | 78.5ms |
| _P95_ | 78.1ms |
| _P50_ | 77.5ms |
| _Tx validation time p50 (ms)_ | 27.4 |
| _End-to-end TPS_ | 760.11 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.34 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 24.3 |
| _P99_ | 112.8ms |
| _P95_ | 54.5ms |
| _P50_ | 19.4ms |
| _Tx validation time p50 (ms)_ | 5.3 |
| _End-to-end TPS_ | 81.60 tx/s |
| _Sustained TPS_ | 76.16 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 81.60 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 183.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 274.1 |
| _P99_ | 274.8ms |
| _P95_ | 274.7ms |
| _P50_ | 274.4ms |
| _Tx validation time p50 (ms)_ | 219.6 |
| _End-to-end TPS_ | 217.78 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 7.26 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 18.3 |
| _P99_ | 29.9ms |
| _P95_ | 21.1ms |
| _P50_ | 18.7ms |
| _Tx validation time p50 (ms)_ | 5.3 |
| _End-to-end TPS_ | 107.98 tx/s |
| _Sustained TPS_ | 104.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 107.98 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 135.9 |
| _P99_ | 138.2ms |
| _P95_ | 138.1ms |
| _P50_ | 135.5ms |
| _Tx validation time p50 (ms)_ | 47.4 |
| _End-to-end TPS_ | 648.31 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.41 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 25.9 |
| _P99_ | 39.1ms |
| _P95_ | 35.4ms |
| _P50_ | 25.3ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 114.82 tx/s |
| _Sustained TPS_ | 114.97 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 76.55 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 180.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 116.3 |
| _P99_ | 117.8ms |
| _P95_ | 117.7ms |
| _P50_ | 116.6ms |
| _Tx validation time p50 (ms)_ | 59.4 |
| _End-to-end TPS_ | 759.42 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 16.88 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 32.2 |
| _P99_ | 45.5ms |
| _P95_ | 40.2ms |
| _P50_ | 31.7ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 91.62 tx/s |
| _Sustained TPS_ | 92.44 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 62.10 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 181.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 151.1 |
| _P99_ | 153.1ms |
| _P95_ | 152.9ms |
| _P50_ | 151.0ms |
| _Tx validation time p50 (ms)_ | 36.5 |
| _End-to-end TPS_ | 584.38 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.99 /s |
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
| _Avg. Confirmation Time (ms)_ | 32.0 |
| _P99_ | 42.1ms |
| _P95_ | 39.8ms |
| _P50_ | 32.6ms |
| _Tx validation time p50 (ms)_ | 7.9 |
| _End-to-end TPS_ | 92.31 tx/s |
| _Sustained TPS_ | 89.91 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 62.57 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
