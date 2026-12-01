--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-01 14:21:32.692806304 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1212.57 | n/a | 24.1 | 24.5 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 177.54 | 182.67 | 5.6 | 12.8 |
| Nodes=1, Growing, fire and forget | 30 | 0.1 | 302.30 | n/a | 96.3 | 99.0 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.3 | 110.84 | 107.15 | 9.0 | 26.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1017.53 | n/a | 28.8 | 29.3 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 193.63 | 197.43 | 5.1 | 6.3 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 722.19 | n/a | 81.3 | 82.9 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 112.09 | 105.43 | 17.7 | 67.3 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 697.63 | n/a | 84.6 | 85.8 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 88.63 | 88.20 | 22.4 | 46.8 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 700.66 | n/a | 83.4 | 85.4 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 100.20 | 92.47 | 19.8 | 42.5 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 697.73 | n/a | 124.8 | 125.9 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 113.73 | 109.81 | 25.9 | 38.7 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 727.44 | n/a | 114.0 | 122.6 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 90.02 | 88.27 | 32.8 | 47.3 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 692.27 | n/a | 127.1 | 129.3 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 92.74 | 91.56 | 32.2 | 43.7 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 24.1 |
| _P99_ | 24.6ms |
| _P95_ | 24.5ms |
| _P50_ | 24.3ms |
| _Tx validation time p50 (ms)_ | 8.7 |
| _End-to-end TPS_ | 1212.57 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 80.84 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.6 |
| _P99_ | 15.8ms |
| _P95_ | 12.8ms |
| _P50_ | 4.3ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 177.54 tx/s |
| _Sustained TPS_ | 182.67 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 177.54 /s |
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
| _Avg. Confirmation Time (ms)_ | 96.3 |
| _P99_ | 99.1ms |
| _P95_ | 99.0ms |
| _P50_ | 98.8ms |
| _Tx validation time p50 (ms)_ | 10.8 |
| _End-to-end TPS_ | 302.30 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.15 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 9.0 |
| _P99_ | 41.3ms |
| _P95_ | 26.6ms |
| _P50_ | 5.4ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 110.84 tx/s |
| _Sustained TPS_ | 107.15 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 110.84 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 28.8 |
| _P99_ | 29.3ms |
| _P95_ | 29.3ms |
| _P50_ | 29.0ms |
| _Tx validation time p50 (ms)_ | 11.5 |
| _End-to-end TPS_ | 1017.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 67.84 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 169.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.1 |
| _P99_ | 9.4ms |
| _P95_ | 6.3ms |
| _P50_ | 4.8ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 193.63 tx/s |
| _Sustained TPS_ | 197.43 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 193.63 /s |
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
| _Avg. Confirmation Time (ms)_ | 81.3 |
| _P99_ | 82.9ms |
| _P95_ | 82.9ms |
| _P50_ | 81.9ms |
| _Tx validation time p50 (ms)_ | 20.8 |
| _End-to-end TPS_ | 722.19 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.07 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.7 |
| _P99_ | 85.1ms |
| _P95_ | 67.3ms |
| _P50_ | 12.1ms |
| _Tx validation time p50 (ms)_ | 3.2 |
| _End-to-end TPS_ | 112.09 tx/s |
| _Sustained TPS_ | 105.43 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 112.09 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 84.6 |
| _P99_ | 85.9ms |
| _P95_ | 85.8ms |
| _P50_ | 85.0ms |
| _Tx validation time p50 (ms)_ | 40.2 |
| _End-to-end TPS_ | 697.63 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.25 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.4 |
| _P99_ | 55.2ms |
| _P95_ | 46.8ms |
| _P50_ | 17.2ms |
| _Tx validation time p50 (ms)_ | 5.8 |
| _End-to-end TPS_ | 88.63 tx/s |
| _Sustained TPS_ | 88.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 88.63 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 83.4 |
| _P99_ | 85.5ms |
| _P95_ | 85.4ms |
| _P50_ | 83.9ms |
| _Tx validation time p50 (ms)_ | 23.3 |
| _End-to-end TPS_ | 700.66 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.36 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 171.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 19.8 |
| _P99_ | 46.0ms |
| _P95_ | 42.5ms |
| _P50_ | 17.3ms |
| _Tx validation time p50 (ms)_ | 4.7 |
| _End-to-end TPS_ | 100.20 tx/s |
| _Sustained TPS_ | 92.47 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 100.20 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 124.8 |
| _P99_ | 126.0ms |
| _P95_ | 125.9ms |
| _P50_ | 125.4ms |
| _Tx validation time p50 (ms)_ | 38.8 |
| _End-to-end TPS_ | 697.73 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.51 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 171.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 25.9 |
| _P99_ | 43.1ms |
| _P95_ | 38.7ms |
| _P50_ | 24.1ms |
| _Tx validation time p50 (ms)_ | 6.4 |
| _End-to-end TPS_ | 113.73 tx/s |
| _Sustained TPS_ | 109.81 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 77.08 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 114.0 |
| _P99_ | 122.8ms |
| _P95_ | 122.6ms |
| _P50_ | 119.9ms |
| _Tx validation time p50 (ms)_ | 38.2 |
| _End-to-end TPS_ | 727.44 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 16.17 /s |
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
| _Avg. Confirmation Time (ms)_ | 32.8 |
| _P99_ | 54.1ms |
| _P95_ | 47.3ms |
| _P50_ | 31.1ms |
| _Tx validation time p50 (ms)_ | 8.5 |
| _End-to-end TPS_ | 90.02 tx/s |
| _Sustained TPS_ | 88.27 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 61.01 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 127.1 |
| _P99_ | 129.4ms |
| _P95_ | 129.3ms |
| _P50_ | 127.9ms |
| _Tx validation time p50 (ms)_ | 43.9 |
| _End-to-end TPS_ | 692.27 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.38 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 32.2 |
| _P99_ | 47.3ms |
| _P95_ | 43.7ms |
| _P50_ | 30.4ms |
| _Tx validation time p50 (ms)_ | 8.1 |
| _End-to-end TPS_ | 92.74 tx/s |
| _Sustained TPS_ | 91.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 61.83 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
