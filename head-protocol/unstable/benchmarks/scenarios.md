--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-24 14:15:22.553708818 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 850.51 | n/a | 34.5 | 35.1 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 190.30 | 194.50 | 5.2 | 6.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 645.71 | n/a | 45.5 | 46.3 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 147.39 | 145.38 | 6.7 | 8.0 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 653.47 | n/a | 44.7 | 45.7 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 175.88 | 173.90 | 5.6 | 6.7 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 768.85 | n/a | 74.6 | 77.0 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 120.46 | 121.98 | 16.4 | 22.3 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 581.01 | n/a | 100.3 | 101.6 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 87.91 | 85.48 | 22.5 | 31.2 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 692.12 | n/a | 84.5 | 85.7 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 93.82 | 89.51 | 21.1 | 28.1 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 716.01 | n/a | 120.6 | 125.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 105.46 | 103.66 | 28.0 | 34.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 679.36 | n/a | 127.7 | 131.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 80.69 | 81.10 | 36.6 | 41.7 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 604.42 | n/a | 144.5 | 147.0 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 87.37 | 85.81 | 33.6 | 41.1 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.5 |
| _P99_ | 35.1ms |
| _P95_ | 35.1ms |
| _P50_ | 34.8ms |
| _Tx validation time p50 (ms)_ | 12.7 |
| _End-to-end TPS_ | 850.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.70 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.2 |
| _P99_ | 7.1ms |
| _P95_ | 6.3ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 190.30 tx/s |
| _Sustained TPS_ | 194.50 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 190.30 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 45.5 |
| _P99_ | 46.4ms |
| _P95_ | 46.3ms |
| _P50_ | 45.9ms |
| _Tx validation time p50 (ms)_ | 11.6 |
| _End-to-end TPS_ | 645.71 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 43.05 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 175.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.7 |
| _P99_ | 14.9ms |
| _P95_ | 8.0ms |
| _P50_ | 6.3ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 147.39 tx/s |
| _Sustained TPS_ | 145.38 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 147.39 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 44.7 |
| _P99_ | 45.7ms |
| _P95_ | 45.7ms |
| _P50_ | 45.2ms |
| _Tx validation time p50 (ms)_ | 14.3 |
| _End-to-end TPS_ | 653.47 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 43.56 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.8 |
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
| _P99_ | 7.5ms |
| _P95_ | 6.7ms |
| _P50_ | 5.5ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 175.88 tx/s |
| _Sustained TPS_ | 173.90 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 175.88 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 74.6 |
| _P99_ | 77.1ms |
| _P95_ | 77.0ms |
| _P50_ | 76.0ms |
| _Tx validation time p50 (ms)_ | 28.2 |
| _End-to-end TPS_ | 768.85 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.63 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.4 |
| _P99_ | 28.9ms |
| _P95_ | 22.3ms |
| _P50_ | 15.8ms |
| _Tx validation time p50 (ms)_ | 4.9 |
| _End-to-end TPS_ | 120.46 tx/s |
| _Sustained TPS_ | 121.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 120.46 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 100.3 |
| _P99_ | 101.7ms |
| _P95_ | 101.6ms |
| _P50_ | 100.4ms |
| _Tx validation time p50 (ms)_ | 35.1 |
| _End-to-end TPS_ | 581.01 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.37 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.5 |
| _P99_ | 35.4ms |
| _P95_ | 31.2ms |
| _P50_ | 21.7ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 87.91 tx/s |
| _Sustained TPS_ | 85.48 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 87.91 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 84.5 |
| _P99_ | 86.1ms |
| _P95_ | 85.7ms |
| _P50_ | 85.3ms |
| _Tx validation time p50 (ms)_ | 30.0 |
| _End-to-end TPS_ | 692.12 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.07 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.1 |
| _P99_ | 34.2ms |
| _P95_ | 28.1ms |
| _P50_ | 20.6ms |
| _Tx validation time p50 (ms)_ | 5.7 |
| _End-to-end TPS_ | 93.82 tx/s |
| _Sustained TPS_ | 89.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 93.82 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 120.6 |
| _P99_ | 125.4ms |
| _P95_ | 125.3ms |
| _P50_ | 120.7ms |
| _Tx validation time p50 (ms)_ | 63.9 |
| _End-to-end TPS_ | 716.01 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.91 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.0 |
| _P99_ | 36.6ms |
| _P95_ | 34.8ms |
| _P50_ | 27.5ms |
| _Tx validation time p50 (ms)_ | 7.1 |
| _End-to-end TPS_ | 105.46 tx/s |
| _Sustained TPS_ | 103.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 71.48 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 127.7 |
| _P99_ | 131.6ms |
| _P95_ | 131.5ms |
| _P50_ | 129.2ms |
| _Tx validation time p50 (ms)_ | 54.4 |
| _End-to-end TPS_ | 679.36 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.10 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 36.6 |
| _P99_ | 46.6ms |
| _P95_ | 41.7ms |
| _P50_ | 36.6ms |
| _Tx validation time p50 (ms)_ | 10.1 |
| _End-to-end TPS_ | 80.69 tx/s |
| _Sustained TPS_ | 81.10 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 54.69 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 176.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 144.5 |
| _P99_ | 147.3ms |
| _P95_ | 147.0ms |
| _P50_ | 145.4ms |
| _Tx validation time p50 (ms)_ | 48.0 |
| _End-to-end TPS_ | 604.42 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.43 /s |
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
| _Avg. Confirmation Time (ms)_ | 33.6 |
| _P99_ | 47.2ms |
| _P95_ | 41.1ms |
| _P50_ | 33.4ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 87.37 tx/s |
| _Sustained TPS_ | 85.81 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 59.22 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
