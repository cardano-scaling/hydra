--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-02 12:21:45.450459697 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 875.08 | n/a | 33.5 | 34.1 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 178.17 | 178.19 | 5.5 | 7.2 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 797.52 | n/a | 36.7 | 37.4 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 137.07 | 135.70 | 7.2 | 9.8 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 878.92 | n/a | 33.3 | 34.0 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 161.89 | 158.66 | 6.1 | 6.7 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 757.55 | n/a | 77.8 | 78.3 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 115.44 | 115.25 | 17.1 | 23.1 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 645.63 | n/a | 90.9 | 91.9 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 86.07 | 84.79 | 22.9 | 28.8 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 660.10 | n/a | 88.7 | 90.6 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 84.10 | 81.06 | 23.6 | 33.1 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 611.85 | n/a | 144.7 | 146.4 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.0 | 94.01 | 91.37 | 31.6 | 39.2 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 569.07 | n/a | 155.2 | 157.2 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 78.26 | 77.79 | 37.6 | 44.5 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 515.92 | n/a | 171.0 | 174.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 81.33 | 77.98 | 36.5 | 47.4 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.5 |
| _P99_ | 34.1ms |
| _P95_ | 34.1ms |
| _P50_ | 33.7ms |
| _Tx validation time p50 (ms)_ | 11.0 |
| _End-to-end TPS_ | 875.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 58.34 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.5 |
| _P99_ | 8.6ms |
| _P95_ | 7.2ms |
| _P50_ | 5.3ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 178.17 tx/s |
| _Sustained TPS_ | 178.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 178.17 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 170.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 36.7 |
| _P99_ | 37.4ms |
| _P95_ | 37.4ms |
| _P50_ | 37.0ms |
| _Tx validation time p50 (ms)_ | 10.9 |
| _End-to-end TPS_ | 797.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 53.17 /s |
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
| _Avg. Confirmation Time (ms)_ | 7.2 |
| _P99_ | 10.5ms |
| _P95_ | 9.8ms |
| _P50_ | 7.0ms |
| _Tx validation time p50 (ms)_ | 2.1 |
| _End-to-end TPS_ | 137.07 tx/s |
| _Sustained TPS_ | 135.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 137.07 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.3 |
| _P99_ | 34.0ms |
| _P95_ | 34.0ms |
| _P50_ | 33.6ms |
| _Tx validation time p50 (ms)_ | 10.4 |
| _End-to-end TPS_ | 878.92 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 58.59 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.1 |
| _P99_ | 8.2ms |
| _P95_ | 6.7ms |
| _P50_ | 5.9ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 161.89 tx/s |
| _Sustained TPS_ | 158.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 161.89 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 170.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 77.8 |
| _P99_ | 78.4ms |
| _P95_ | 78.3ms |
| _P50_ | 78.0ms |
| _Tx validation time p50 (ms)_ | 25.4 |
| _End-to-end TPS_ | 757.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.25 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.1 |
| _P99_ | 25.1ms |
| _P95_ | 23.1ms |
| _P50_ | 16.2ms |
| _Tx validation time p50 (ms)_ | 4.9 |
| _End-to-end TPS_ | 115.44 tx/s |
| _Sustained TPS_ | 115.25 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 115.44 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 90.9 |
| _P99_ | 92.4ms |
| _P95_ | 91.9ms |
| _P50_ | 91.3ms |
| _Tx validation time p50 (ms)_ | 30.9 |
| _End-to-end TPS_ | 645.63 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.52 /s |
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
| _Avg. Confirmation Time (ms)_ | 22.9 |
| _P99_ | 33.5ms |
| _P95_ | 28.8ms |
| _P50_ | 22.5ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 86.07 tx/s |
| _Sustained TPS_ | 84.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 86.07 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 88.7 |
| _P99_ | 90.7ms |
| _P95_ | 90.6ms |
| _P50_ | 89.1ms |
| _Tx validation time p50 (ms)_ | 29.6 |
| _End-to-end TPS_ | 660.10 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.00 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.6 |
| _P99_ | 37.2ms |
| _P95_ | 33.1ms |
| _P50_ | 22.9ms |
| _Tx validation time p50 (ms)_ | 6.5 |
| _End-to-end TPS_ | 84.10 tx/s |
| _Sustained TPS_ | 81.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 84.10 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 144.7 |
| _P99_ | 146.5ms |
| _P95_ | 146.4ms |
| _P50_ | 145.7ms |
| _Tx validation time p50 (ms)_ | 51.9 |
| _End-to-end TPS_ | 611.85 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.60 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 31.6 |
| _P99_ | 41.7ms |
| _P95_ | 39.2ms |
| _P50_ | 31.9ms |
| _Tx validation time p50 (ms)_ | 8.6 |
| _End-to-end TPS_ | 94.01 tx/s |
| _Sustained TPS_ | 91.37 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 62.68 /s |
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
| _Avg. Confirmation Time (ms)_ | 155.2 |
| _P99_ | 157.3ms |
| _P95_ | 157.2ms |
| _P50_ | 155.3ms |
| _Tx validation time p50 (ms)_ | 45.2 |
| _End-to-end TPS_ | 569.07 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.65 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 171.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 37.6 |
| _P99_ | 47.9ms |
| _P95_ | 44.5ms |
| _P50_ | 37.3ms |
| _Tx validation time p50 (ms)_ | 11.1 |
| _End-to-end TPS_ | 78.26 tx/s |
| _Sustained TPS_ | 77.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 53.04 /s |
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
| _Avg. Confirmation Time (ms)_ | 171.0 |
| _P99_ | 174.2ms |
| _P95_ | 174.1ms |
| _P50_ | 172.1ms |
| _Tx validation time p50 (ms)_ | 75.0 |
| _End-to-end TPS_ | 515.92 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.46 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 36.5 |
| _P99_ | 50.0ms |
| _P95_ | 47.4ms |
| _P50_ | 35.9ms |
| _Tx validation time p50 (ms)_ | 10.4 |
| _End-to-end TPS_ | 81.33 tx/s |
| _Sustained TPS_ | 77.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 55.13 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
