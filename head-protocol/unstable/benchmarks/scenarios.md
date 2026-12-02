--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-02 11:31:59.473059162 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 789.65 | n/a | 37.0 | 37.7 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 174.05 | 170.28 | 5.7 | 7.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 818.82 | n/a | 35.5 | 36.4 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 159.64 | 161.13 | 6.2 | 7.4 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 834.27 | n/a | 35.0 | 35.7 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 165.56 | 163.09 | 6.0 | 7.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 731.97 | n/a | 80.3 | 81.7 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 120.12 | 118.53 | 16.5 | 21.2 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 620.18 | n/a | 94.6 | 95.5 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 96.33 | 95.70 | 20.5 | 24.9 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 717.16 | n/a | 81.7 | 82.8 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 90.86 | 87.95 | 21.8 | 27.4 |
| Nodes=3, Constant, fire and forget | 90 | 0.2 | 567.61 | n/a | 154.5 | 157.7 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 97.42 | 96.62 | 30.5 | 37.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 502.24 | n/a | 174.8 | 177.6 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 80.83 | 80.11 | 36.8 | 43.9 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 610.98 | n/a | 143.1 | 146.7 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 88.09 | 86.36 | 33.6 | 41.9 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 37.0 |
| _P99_ | 37.8ms |
| _P95_ | 37.7ms |
| _P50_ | 37.3ms |
| _Tx validation time p50 (ms)_ | 19.9 |
| _End-to-end TPS_ | 789.65 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 52.64 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.7 |
| _P99_ | 12.0ms |
| _P95_ | 7.3ms |
| _P50_ | 5.2ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 174.05 tx/s |
| _Sustained TPS_ | 170.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 174.05 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 35.5 |
| _P99_ | 36.4ms |
| _P95_ | 36.4ms |
| _P50_ | 35.9ms |
| _Tx validation time p50 (ms)_ | 16.3 |
| _End-to-end TPS_ | 818.82 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 54.59 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.2 |
| _P99_ | 7.7ms |
| _P95_ | 7.4ms |
| _P50_ | 6.2ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 159.64 tx/s |
| _Sustained TPS_ | 161.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 159.64 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 35.0 |
| _P99_ | 35.7ms |
| _P95_ | 35.7ms |
| _P50_ | 35.3ms |
| _Tx validation time p50 (ms)_ | 11.6 |
| _End-to-end TPS_ | 834.27 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 55.62 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.4 |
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
| _P99_ | 8.0ms |
| _P95_ | 7.8ms |
| _P50_ | 5.8ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 165.56 tx/s |
| _Sustained TPS_ | 163.09 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 165.56 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 170.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 80.3 |
| _P99_ | 81.8ms |
| _P95_ | 81.7ms |
| _P50_ | 80.6ms |
| _Tx validation time p50 (ms)_ | 36.0 |
| _End-to-end TPS_ | 731.97 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.40 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.5 |
| _P99_ | 26.2ms |
| _P95_ | 21.2ms |
| _P50_ | 16.2ms |
| _Tx validation time p50 (ms)_ | 5.4 |
| _End-to-end TPS_ | 120.12 tx/s |
| _Sustained TPS_ | 118.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 120.12 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 94.6 |
| _P99_ | 95.6ms |
| _P95_ | 95.5ms |
| _P50_ | 95.0ms |
| _Tx validation time p50 (ms)_ | 23.6 |
| _End-to-end TPS_ | 620.18 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.67 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.5 |
| _P99_ | 25.9ms |
| _P95_ | 24.9ms |
| _P50_ | 20.4ms |
| _Tx validation time p50 (ms)_ | 5.7 |
| _End-to-end TPS_ | 96.33 tx/s |
| _Sustained TPS_ | 95.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 96.33 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 81.7 |
| _P99_ | 82.9ms |
| _P95_ | 82.8ms |
| _P50_ | 82.0ms |
| _Tx validation time p50 (ms)_ | 30.0 |
| _End-to-end TPS_ | 717.16 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.91 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.8 |
| _P99_ | 30.6ms |
| _P95_ | 27.4ms |
| _P50_ | 21.6ms |
| _Tx validation time p50 (ms)_ | 5.8 |
| _End-to-end TPS_ | 90.86 tx/s |
| _Sustained TPS_ | 87.95 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 90.86 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 154.5 |
| _P99_ | 157.8ms |
| _P95_ | 157.7ms |
| _P50_ | 156.2ms |
| _Tx validation time p50 (ms)_ | 63.3 |
| _End-to-end TPS_ | 567.61 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.61 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.5 |
| _P99_ | 40.3ms |
| _P95_ | 37.8ms |
| _P50_ | 30.7ms |
| _Tx validation time p50 (ms)_ | 7.8 |
| _End-to-end TPS_ | 97.42 tx/s |
| _Sustained TPS_ | 96.62 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 64.95 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 171.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 174.8 |
| _P99_ | 177.9ms |
| _P95_ | 177.6ms |
| _P50_ | 176.7ms |
| _Tx validation time p50 (ms)_ | 54.5 |
| _End-to-end TPS_ | 502.24 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.16 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 36.8 |
| _P99_ | 45.3ms |
| _P95_ | 43.9ms |
| _P50_ | 37.2ms |
| _Tx validation time p50 (ms)_ | 10.6 |
| _End-to-end TPS_ | 80.83 tx/s |
| _Sustained TPS_ | 80.11 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 53.89 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 143.1 |
| _P99_ | 146.7ms |
| _P95_ | 146.7ms |
| _P50_ | 144.1ms |
| _Tx validation time p50 (ms)_ | 61.8 |
| _End-to-end TPS_ | 610.98 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.58 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 171.9 |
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
| _P99_ | 44.4ms |
| _P95_ | 41.9ms |
| _P50_ | 33.3ms |
| _Tx validation time p50 (ms)_ | 10.1 |
| _End-to-end TPS_ | 88.09 tx/s |
| _Sustained TPS_ | 86.36 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 59.71 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
