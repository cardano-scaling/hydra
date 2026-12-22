--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 14:10:22.038928081 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 888.35 | n/a | 33.2 | 33.6 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 193.78 | 195.74 | 5.1 | 6.0 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 866.50 | n/a | 33.8 | 34.4 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 142.15 | 140.25 | 6.9 | 8.9 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 876.79 | n/a | 33.4 | 34.0 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 179.85 | 178.28 | 5.5 | 6.2 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 720.73 | n/a | 81.5 | 82.1 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 135.34 | 133.21 | 14.6 | 23.4 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 657.05 | n/a | 89.0 | 91.0 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 102.95 | 100.97 | 19.0 | 26.6 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 770.01 | n/a | 76.1 | 77.6 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 106.62 | 102.29 | 18.5 | 24.3 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 645.80 | n/a | 136.2 | 139.1 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.8 | 113.21 | 111.58 | 26.3 | 32.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 701.52 | n/a | 123.4 | 126.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 87.63 | 86.04 | 33.8 | 40.4 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 615.89 | n/a | 143.3 | 145.9 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 90.14 | 88.32 | 32.9 | 40.5 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.2 |
| _P99_ | 33.6ms |
| _P95_ | 33.6ms |
| _P50_ | 33.4ms |
| _Tx validation time p50 (ms)_ | 13.8 |
| _End-to-end TPS_ | 888.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 59.22 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.1 |
| _P99_ | 9.5ms |
| _P95_ | 6.0ms |
| _P50_ | 4.8ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 193.78 tx/s |
| _Sustained TPS_ | 195.74 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 193.78 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 171.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.8 |
| _P99_ | 34.4ms |
| _P95_ | 34.4ms |
| _P50_ | 34.1ms |
| _Tx validation time p50 (ms)_ | 10.7 |
| _End-to-end TPS_ | 866.50 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 57.77 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.9 |
| _P99_ | 14.3ms |
| _P95_ | 8.9ms |
| _P50_ | 6.4ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 142.15 tx/s |
| _Sustained TPS_ | 140.25 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 142.15 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.4 |
| _P99_ | 34.0ms |
| _P95_ | 34.0ms |
| _P50_ | 33.8ms |
| _Tx validation time p50 (ms)_ | 10.1 |
| _End-to-end TPS_ | 876.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 58.45 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.5 |
| _P99_ | 6.4ms |
| _P95_ | 6.2ms |
| _P50_ | 5.5ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 179.85 tx/s |
| _Sustained TPS_ | 178.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 179.85 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 81.5 |
| _P99_ | 82.6ms |
| _P95_ | 82.1ms |
| _P50_ | 81.9ms |
| _Tx validation time p50 (ms)_ | 24.1 |
| _End-to-end TPS_ | 720.73 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.02 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.6 |
| _P99_ | 25.3ms |
| _P95_ | 23.4ms |
| _P50_ | 14.1ms |
| _Tx validation time p50 (ms)_ | 3.5 |
| _End-to-end TPS_ | 135.34 tx/s |
| _Sustained TPS_ | 133.21 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 135.34 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 89.0 |
| _P99_ | 91.1ms |
| _P95_ | 91.0ms |
| _P50_ | 89.6ms |
| _Tx validation time p50 (ms)_ | 26.4 |
| _End-to-end TPS_ | 657.05 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.90 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 19.0 |
| _P99_ | 31.5ms |
| _P95_ | 26.6ms |
| _P50_ | 19.0ms |
| _Tx validation time p50 (ms)_ | 6.2 |
| _End-to-end TPS_ | 102.95 tx/s |
| _Sustained TPS_ | 100.97 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 102.95 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 76.1 |
| _P99_ | 77.7ms |
| _P95_ | 77.6ms |
| _P50_ | 76.6ms |
| _Tx validation time p50 (ms)_ | 27.9 |
| _End-to-end TPS_ | 770.01 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.67 /s |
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
| _Avg. Confirmation Time (ms)_ | 18.5 |
| _P99_ | 29.1ms |
| _P95_ | 24.3ms |
| _P50_ | 18.1ms |
| _Tx validation time p50 (ms)_ | 6.5 |
| _End-to-end TPS_ | 106.62 tx/s |
| _Sustained TPS_ | 102.29 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 106.62 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 136.2 |
| _P99_ | 139.2ms |
| _P95_ | 139.1ms |
| _P50_ | 135.4ms |
| _Tx validation time p50 (ms)_ | 49.5 |
| _End-to-end TPS_ | 645.80 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.35 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 26.3 |
| _P99_ | 34.6ms |
| _P95_ | 32.4ms |
| _P50_ | 25.9ms |
| _Tx validation time p50 (ms)_ | 6.5 |
| _End-to-end TPS_ | 113.21 tx/s |
| _Sustained TPS_ | 111.58 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 76.73 /s |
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
| _Avg. Confirmation Time (ms)_ | 123.4 |
| _P99_ | 126.9ms |
| _P95_ | 126.5ms |
| _P50_ | 122.7ms |
| _Tx validation time p50 (ms)_ | 59.4 |
| _End-to-end TPS_ | 701.52 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.59 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 33.8 |
| _P99_ | 44.4ms |
| _P95_ | 40.4ms |
| _P50_ | 33.4ms |
| _Tx validation time p50 (ms)_ | 9.1 |
| _End-to-end TPS_ | 87.63 tx/s |
| _Sustained TPS_ | 86.04 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 59.39 /s |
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
| _Avg. Confirmation Time (ms)_ | 143.3 |
| _P99_ | 146.0ms |
| _P95_ | 145.9ms |
| _P50_ | 143.8ms |
| _Tx validation time p50 (ms)_ | 50.3 |
| _End-to-end TPS_ | 615.89 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.69 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 32.9 |
| _P99_ | 43.4ms |
| _P95_ | 40.5ms |
| _P50_ | 32.9ms |
| _Tx validation time p50 (ms)_ | 9.7 |
| _End-to-end TPS_ | 90.14 tx/s |
| _Sustained TPS_ | 88.32 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 61.09 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
