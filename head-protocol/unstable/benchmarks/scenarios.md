--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-23 10:06:10.650543503 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 880.20 | n/a | 33.0 | 33.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 173.95 | 173.44 | 5.7 | 8.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 783.55 | n/a | 37.4 | 38.1 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 156.00 | 157.26 | 6.3 | 7.8 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 805.46 | n/a | 36.3 | 37.0 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 157.80 | 159.47 | 6.3 | 8.6 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 854.36 | n/a | 68.3 | 69.3 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 126.87 | 123.84 | 15.6 | 19.6 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 667.47 | n/a | 87.3 | 89.6 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 90.11 | 90.60 | 22.0 | 29.0 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 599.54 | n/a | 98.5 | 99.3 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 91.07 | 86.72 | 21.7 | 29.0 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 603.76 | n/a | 146.1 | 147.8 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.0 | 94.67 | 94.70 | 31.1 | 36.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 674.12 | n/a | 127.4 | 133.2 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 78.38 | 80.26 | 37.9 | 46.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 548.52 | n/a | 161.0 | 163.4 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 85.29 | 82.94 | 34.8 | 43.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 33.0 |
| _P99_ | 33.9ms |
| _P95_ | 33.8ms |
| _P50_ | 33.2ms |
| _Tx validation time p50 (ms)_ | 12.4 |
| _End-to-end TPS_ | 880.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 58.68 /s |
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
| _Avg. Confirmation Time (ms)_ | 5.7 |
| _P99_ | 8.6ms |
| _P95_ | 8.3ms |
| _P50_ | 5.3ms |
| _Tx validation time p50 (ms)_ | 2.0 |
| _End-to-end TPS_ | 173.95 tx/s |
| _Sustained TPS_ | 173.44 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 173.95 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 37.4 |
| _P99_ | 38.1ms |
| _P95_ | 38.1ms |
| _P50_ | 37.7ms |
| _Tx validation time p50 (ms)_ | 13.2 |
| _End-to-end TPS_ | 783.55 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 52.24 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.3 |
| _P99_ | 8.2ms |
| _P95_ | 7.8ms |
| _P50_ | 6.1ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 156.00 tx/s |
| _Sustained TPS_ | 157.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 156.00 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 36.3 |
| _P99_ | 37.1ms |
| _P95_ | 37.0ms |
| _P50_ | 36.4ms |
| _Tx validation time p50 (ms)_ | 12.7 |
| _End-to-end TPS_ | 805.46 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 53.70 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.3 |
| _P99_ | 13.3ms |
| _P95_ | 8.6ms |
| _P50_ | 5.8ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 157.80 tx/s |
| _Sustained TPS_ | 159.47 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 157.80 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 68.3 |
| _P99_ | 69.3ms |
| _P95_ | 69.3ms |
| _P50_ | 68.8ms |
| _Tx validation time p50 (ms)_ | 25.7 |
| _End-to-end TPS_ | 854.36 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 28.48 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 15.6 |
| _P99_ | 20.7ms |
| _P95_ | 19.6ms |
| _P50_ | 15.1ms |
| _Tx validation time p50 (ms)_ | 4.1 |
| _End-to-end TPS_ | 126.87 tx/s |
| _Sustained TPS_ | 123.84 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 126.87 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 87.3 |
| _P99_ | 89.7ms |
| _P95_ | 89.6ms |
| _P50_ | 88.0ms |
| _Tx validation time p50 (ms)_ | 25.8 |
| _End-to-end TPS_ | 667.47 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.25 /s |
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
| _Avg. Confirmation Time (ms)_ | 22.0 |
| _P99_ | 32.5ms |
| _P95_ | 29.0ms |
| _P50_ | 21.6ms |
| _Tx validation time p50 (ms)_ | 6.1 |
| _End-to-end TPS_ | 90.11 tx/s |
| _Sustained TPS_ | 90.60 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 90.11 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 98.5 |
| _P99_ | 99.3ms |
| _P95_ | 99.3ms |
| _P50_ | 98.9ms |
| _Tx validation time p50 (ms)_ | 28.7 |
| _End-to-end TPS_ | 599.54 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.98 /s |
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
| _Avg. Confirmation Time (ms)_ | 21.7 |
| _P99_ | 31.9ms |
| _P95_ | 29.0ms |
| _P50_ | 21.7ms |
| _Tx validation time p50 (ms)_ | 7.5 |
| _End-to-end TPS_ | 91.07 tx/s |
| _Sustained TPS_ | 86.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 91.07 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 146.1 |
| _P99_ | 147.9ms |
| _P95_ | 147.8ms |
| _P50_ | 147.1ms |
| _Tx validation time p50 (ms)_ | 47.0 |
| _End-to-end TPS_ | 603.76 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.42 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 31.1 |
| _P99_ | 39.6ms |
| _P95_ | 36.8ms |
| _P50_ | 31.6ms |
| _Tx validation time p50 (ms)_ | 8.6 |
| _End-to-end TPS_ | 94.67 tx/s |
| _Sustained TPS_ | 94.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 64.16 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 127.4 |
| _P99_ | 133.3ms |
| _P95_ | 133.2ms |
| _P50_ | 129.1ms |
| _Tx validation time p50 (ms)_ | 49.8 |
| _End-to-end TPS_ | 674.12 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.98 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 37.9 |
| _P99_ | 53.8ms |
| _P95_ | 46.2ms |
| _P50_ | 38.2ms |
| _Tx validation time p50 (ms)_ | 10.6 |
| _End-to-end TPS_ | 78.38 tx/s |
| _Sustained TPS_ | 80.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 52.25 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 179.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 161.0 |
| _P99_ | 163.5ms |
| _P95_ | 163.4ms |
| _P50_ | 162.3ms |
| _Tx validation time p50 (ms)_ | 59.4 |
| _End-to-end TPS_ | 548.52 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.19 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.8 |
| _P99_ | 46.6ms |
| _P95_ | 43.2ms |
| _P50_ | 35.1ms |
| _Tx validation time p50 (ms)_ | 10.6 |
| _End-to-end TPS_ | 85.29 tx/s |
| _Sustained TPS_ | 82.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 56.86 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
