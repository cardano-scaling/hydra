--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-21 14:11:26.432260759 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1140.96 | n/a | 25.6 | 26.0 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 162.71 | 208.72 | 6.1 | 9.8 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1008.42 | n/a | 29.0 | 29.5 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.4 | 67.83 | 173.51 | 14.7 | 32.3 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1013.47 | n/a | 28.9 | 29.4 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 183.77 | 180.04 | 5.4 | 7.6 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 1049.04 | n/a | 56.0 | 57.0 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 155.08 | 158.21 | 12.8 | 17.7 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 812.29 | n/a | 71.9 | 72.9 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 112.04 | 112.09 | 17.6 | 24.1 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 820.87 | n/a | 71.5 | 72.7 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 116.49 | 110.26 | 17.0 | 24.2 |
| Nodes=3, Constant, fire and forget | 90 | 1.3 | 69.95 | n/a | 1281.2 | 1286.4 |
| Nodes=3, Constant, wait for tx valid | 90 | 2.7 | 33.12 | 36.69 | 86.3 | 316.7 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 616.09 | n/a | 143.3 | 144.3 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.7 | 53.79 | 53.61 | 55.3 | 242.8 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 761.86 | n/a | 115.0 | 117.8 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 91.33 | 85.80 | 32.5 | 62.4 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 25.6 |
| _P99_ | 26.1ms |
| _P95_ | 26.0ms |
| _P50_ | 25.8ms |
| _Tx validation time p50 (ms)_ | 9.3 |
| _End-to-end TPS_ | 1140.96 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 76.06 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.1 |
| _P99_ | 37.4ms |
| _P95_ | 9.8ms |
| _P50_ | 4.3ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 162.71 tx/s |
| _Sustained TPS_ | 208.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 162.71 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.0 |
| _P99_ | 29.6ms |
| _P95_ | 29.5ms |
| _P50_ | 29.2ms |
| _Tx validation time p50 (ms)_ | 10.4 |
| _End-to-end TPS_ | 1008.42 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 67.23 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.7 |
| _P99_ | 174.5ms |
| _P95_ | 32.3ms |
| _P50_ | 5.4ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 67.83 tx/s |
| _Sustained TPS_ | 173.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 67.83 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 28.9 |
| _P99_ | 29.4ms |
| _P95_ | 29.4ms |
| _P50_ | 29.1ms |
| _Tx validation time p50 (ms)_ | 15.6 |
| _End-to-end TPS_ | 1013.47 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 67.56 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.4 |
| _P99_ | 11.5ms |
| _P95_ | 7.6ms |
| _P50_ | 4.9ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 183.77 tx/s |
| _Sustained TPS_ | 180.04 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 183.77 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 56.0 |
| _P99_ | 57.1ms |
| _P95_ | 57.0ms |
| _P50_ | 56.2ms |
| _Tx validation time p50 (ms)_ | 20.0 |
| _End-to-end TPS_ | 1049.04 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.97 /s |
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
| _Avg. Confirmation Time (ms)_ | 12.8 |
| _P99_ | 22.3ms |
| _P95_ | 17.7ms |
| _P50_ | 12.2ms |
| _Tx validation time p50 (ms)_ | 3.1 |
| _End-to-end TPS_ | 155.08 tx/s |
| _Sustained TPS_ | 158.21 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 155.08 /s |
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
| _Avg. Confirmation Time (ms)_ | 71.9 |
| _P99_ | 73.3ms |
| _P95_ | 72.9ms |
| _P50_ | 72.3ms |
| _Tx validation time p50 (ms)_ | 20.4 |
| _End-to-end TPS_ | 812.29 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.08 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.6 |
| _P99_ | 24.9ms |
| _P95_ | 24.1ms |
| _P50_ | 18.0ms |
| _Tx validation time p50 (ms)_ | 5.9 |
| _End-to-end TPS_ | 112.04 tx/s |
| _Sustained TPS_ | 112.09 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 112.04 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.6 |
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
| _P99_ | 73.0ms |
| _P95_ | 72.7ms |
| _P50_ | 71.7ms |
| _Tx validation time p50 (ms)_ | 24.0 |
| _End-to-end TPS_ | 820.87 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.36 /s |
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
| _Avg. Confirmation Time (ms)_ | 17.0 |
| _P99_ | 27.1ms |
| _P95_ | 24.2ms |
| _P50_ | 16.7ms |
| _Tx validation time p50 (ms)_ | 5.7 |
| _End-to-end TPS_ | 116.49 tx/s |
| _Sustained TPS_ | 110.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 116.49 /s |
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
| _Avg. Confirmation Time (ms)_ | 1281.2 |
| _P99_ | 1286.5ms |
| _P95_ | 1286.4ms |
| _P50_ | 1284.8ms |
| _Tx validation time p50 (ms)_ | 376.7 |
| _End-to-end TPS_ | 69.95 tx/s |
| _Backlog drain time (s)_ | 1.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.55 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 86.3 |
| _P99_ | 384.9ms |
| _P95_ | 316.7ms |
| _P50_ | 32.5ms |
| _Tx validation time p50 (ms)_ | 8.7 |
| _End-to-end TPS_ | 33.12 tx/s |
| _Sustained TPS_ | 36.69 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 22.45 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 143.3 |
| _P99_ | 144.6ms |
| _P95_ | 144.3ms |
| _P50_ | 143.9ms |
| _Tx validation time p50 (ms)_ | 49.5 |
| _End-to-end TPS_ | 616.09 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.69 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 55.3 |
| _P99_ | 364.1ms |
| _P95_ | 242.8ms |
| _P50_ | 30.6ms |
| _Tx validation time p50 (ms)_ | 8.9 |
| _End-to-end TPS_ | 53.79 tx/s |
| _Sustained TPS_ | 53.61 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 36.45 /s |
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
| _Avg. Confirmation Time (ms)_ | 115.0 |
| _P99_ | 117.9ms |
| _P95_ | 117.8ms |
| _P50_ | 115.2ms |
| _Tx validation time p50 (ms)_ | 41.9 |
| _End-to-end TPS_ | 761.86 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 16.93 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 32.5 |
| _P99_ | 119.4ms |
| _P95_ | 62.4ms |
| _P50_ | 27.9ms |
| _Tx validation time p50 (ms)_ | 8.0 |
| _End-to-end TPS_ | 91.33 tx/s |
| _Sustained TPS_ | 85.80 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 61.90 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
