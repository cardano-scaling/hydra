--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-02 15:12:10.599574553 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.1 | 207.03 | n/a | 143.9 | 144.7 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.4 | 79.50 | 80.84 | 12.5 | 40.8 |
| Nodes=1, Growing, fire and forget | 30 | 0.1 | 392.14 | n/a | 75.3 | 76.4 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.4 | 68.36 | 66.46 | 14.6 | 43.3 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 756.31 | n/a | 38.8 | 39.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 177.24 | 170.24 | 5.6 | 6.7 |
| Nodes=2, Constant, fire and forget | 60 | 0.2 | 335.49 | n/a | 176.3 | 178.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 127.07 | 125.65 | 15.6 | 30.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 874.55 | n/a | 67.0 | 68.4 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.8 | 70.85 | 80.20 | 28.0 | 70.6 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 682.93 | n/a | 84.7 | 87.0 |
| Nodes=2, Mixed, wait for tx valid | 60 | 1.5 | 39.15 | 38.15 | 50.9 | 254.5 |
| Nodes=3, Constant, fire and forget | 90 | 0.2 | 452.16 | n/a | 186.5 | 197.7 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 109.16 | 109.40 | 27.2 | 47.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 432.10 | n/a | 205.2 | 207.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.5 | 60.81 | 68.59 | 48.6 | 110.4 |
| Nodes=3, Mixed, fire and forget | 90 | 0.4 | 205.69 | n/a | 421.9 | 435.5 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.6 | 56.56 | 54.57 | 52.6 | 142.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 143.9 |
| _P99_ | 144.7ms |
| _P95_ | 144.7ms |
| _P50_ | 144.4ms |
| _Tx validation time p50 (ms)_ | 118.7 |
| _End-to-end TPS_ | 207.03 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.80 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 12.5 |
| _P99_ | 102.4ms |
| _P95_ | 40.8ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 79.50 tx/s |
| _Sustained TPS_ | 80.84 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 79.50 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 75.3 |
| _P99_ | 76.4ms |
| _P95_ | 76.4ms |
| _P50_ | 76.1ms |
| _Tx validation time p50 (ms)_ | 32.6 |
| _End-to-end TPS_ | 392.14 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.14 /s |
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
| _Avg. Confirmation Time (ms)_ | 14.6 |
| _P99_ | 48.2ms |
| _P95_ | 43.3ms |
| _P50_ | 6.0ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 68.36 tx/s |
| _Sustained TPS_ | 66.46 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 68.36 /s |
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
| _Avg. Confirmation Time (ms)_ | 38.8 |
| _P99_ | 39.5ms |
| _P95_ | 39.5ms |
| _P50_ | 39.2ms |
| _Tx validation time p50 (ms)_ | 16.2 |
| _End-to-end TPS_ | 756.31 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 50.42 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.6 |
| _P99_ | 18.6ms |
| _P95_ | 6.7ms |
| _P50_ | 4.8ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 177.24 tx/s |
| _Sustained TPS_ | 170.24 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 177.24 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 177.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 176.3 |
| _P99_ | 178.6ms |
| _P95_ | 178.6ms |
| _P50_ | 177.5ms |
| _Tx validation time p50 (ms)_ | 28.2 |
| _End-to-end TPS_ | 335.49 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.18 /s |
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
| _Avg. Confirmation Time (ms)_ | 15.6 |
| _P99_ | 42.7ms |
| _P95_ | 30.8ms |
| _P50_ | 12.2ms |
| _Tx validation time p50 (ms)_ | 4.0 |
| _End-to-end TPS_ | 127.07 tx/s |
| _Sustained TPS_ | 125.65 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 127.07 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 67.0 |
| _P99_ | 68.5ms |
| _P95_ | 68.4ms |
| _P50_ | 67.3ms |
| _Tx validation time p50 (ms)_ | 22.9 |
| _End-to-end TPS_ | 874.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 29.15 /s |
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
| _Avg. Confirmation Time (ms)_ | 28.0 |
| _P99_ | 94.6ms |
| _P95_ | 70.6ms |
| _P50_ | 21.2ms |
| _Tx validation time p50 (ms)_ | 5.8 |
| _End-to-end TPS_ | 70.85 tx/s |
| _Sustained TPS_ | 80.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 70.85 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 84.7 |
| _P99_ | 87.1ms |
| _P95_ | 87.0ms |
| _P50_ | 84.2ms |
| _Tx validation time p50 (ms)_ | 22.1 |
| _End-to-end TPS_ | 682.93 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.76 /s |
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
| _Avg. Confirmation Time (ms)_ | 50.9 |
| _P99_ | 337.7ms |
| _P95_ | 254.5ms |
| _P50_ | 18.3ms |
| _Tx validation time p50 (ms)_ | 4.7 |
| _End-to-end TPS_ | 39.15 tx/s |
| _Sustained TPS_ | 38.15 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 39.15 /s |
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
| _Avg. Confirmation Time (ms)_ | 186.5 |
| _P99_ | 197.8ms |
| _P95_ | 197.7ms |
| _P50_ | 182.9ms |
| _Tx validation time p50 (ms)_ | 80.7 |
| _End-to-end TPS_ | 452.16 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 10.05 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 27.2 |
| _P99_ | 54.8ms |
| _P95_ | 47.4ms |
| _P50_ | 24.1ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 109.16 tx/s |
| _Sustained TPS_ | 109.40 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 72.78 /s |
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
| _Avg. Confirmation Time (ms)_ | 205.2 |
| _P99_ | 207.6ms |
| _P95_ | 207.5ms |
| _P50_ | 205.7ms |
| _Tx validation time p50 (ms)_ | 100.4 |
| _End-to-end TPS_ | 432.10 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 9.60 /s |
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
| _Avg. Confirmation Time (ms)_ | 48.6 |
| _P99_ | 205.1ms |
| _P95_ | 110.4ms |
| _P50_ | 34.0ms |
| _Tx validation time p50 (ms)_ | 10.0 |
| _End-to-end TPS_ | 60.81 tx/s |
| _Sustained TPS_ | 68.59 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 41.89 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 182.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 421.9 |
| _P99_ | 435.6ms |
| _P95_ | 435.5ms |
| _P50_ | 418.3ms |
| _Tx validation time p50 (ms)_ | 337.8 |
| _End-to-end TPS_ | 205.69 tx/s |
| _Backlog drain time (s)_ | 0.4 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 4.57 /s |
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
| _Avg. Confirmation Time (ms)_ | 52.6 |
| _P99_ | 171.9ms |
| _P95_ | 142.2ms |
| _P50_ | 39.1ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 56.56 tx/s |
| _Sustained TPS_ | 54.57 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 38.34 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
