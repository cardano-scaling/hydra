--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 19:22:36.862089505 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1446.04 | n/a | 20.2 | 20.6 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 250.77 | 268.66 | 3.9 | 4.8 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1283.40 | n/a | 22.8 | 23.2 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.1 | 229.49 | 229.49 | 4.3 | 5.0 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1496.98 | n/a | 19.5 | 19.9 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 227.32 | 225.61 | 4.3 | 5.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.0 | 1203.23 | n/a | 48.5 | 49.1 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.3 | 188.24 | 192.54 | 10.5 | 14.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 1103.65 | n/a | 53.0 | 54.2 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.4 | 144.12 | 140.89 | 13.7 | 20.1 |
| Nodes=2, Mixed, fire and forget | 60 | 0.0 | 1212.50 | n/a | 48.2 | 49.4 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.4 | 146.59 | 140.98 | 13.5 | 19.3 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 958.30 | n/a | 91.9 | 93.7 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.6 | 149.03 | 148.40 | 19.8 | 24.9 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 844.23 | n/a | 102.1 | 103.6 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 107.38 | 106.92 | 27.5 | 35.3 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 987.25 | n/a | 89.2 | 90.9 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.8 | 116.96 | 114.59 | 25.0 | 32.8 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 20.2 |
| _P99_ | 20.6ms |
| _P95_ | 20.6ms |
| _P50_ | 20.3ms |
| _Tx validation time p50 (ms)_ | 9.5 |
| _End-to-end TPS_ | 1446.04 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 96.40 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 3.9 |
| _P99_ | 9.1ms |
| _P95_ | 4.8ms |
| _P50_ | 3.6ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 250.77 tx/s |
| _Sustained TPS_ | 268.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 250.77 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 22.8 |
| _P99_ | 23.2ms |
| _P95_ | 23.2ms |
| _P50_ | 23.0ms |
| _Tx validation time p50 (ms)_ | 9.1 |
| _End-to-end TPS_ | 1283.40 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 85.56 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.3 |
| _P99_ | 6.5ms |
| _P95_ | 5.0ms |
| _P50_ | 4.1ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 229.49 tx/s |
| _Sustained TPS_ | 229.49 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 229.49 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 19.5 |
| _P99_ | 19.9ms |
| _P95_ | 19.9ms |
| _P50_ | 19.7ms |
| _Tx validation time p50 (ms)_ | 7.5 |
| _End-to-end TPS_ | 1496.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 99.80 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 170.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.3 |
| _P99_ | 8.0ms |
| _P95_ | 5.4ms |
| _P50_ | 4.1ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 227.32 tx/s |
| _Sustained TPS_ | 225.61 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 227.32 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 48.5 |
| _P99_ | 49.4ms |
| _P95_ | 49.1ms |
| _P50_ | 48.6ms |
| _Tx validation time p50 (ms)_ | 20.7 |
| _End-to-end TPS_ | 1203.23 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 40.11 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 10.5 |
| _P99_ | 17.2ms |
| _P95_ | 14.8ms |
| _P50_ | 9.9ms |
| _Tx validation time p50 (ms)_ | 2.6 |
| _End-to-end TPS_ | 188.24 tx/s |
| _Sustained TPS_ | 192.54 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 188.24 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 53.0 |
| _P99_ | 54.2ms |
| _P95_ | 54.2ms |
| _P50_ | 53.2ms |
| _Tx validation time p50 (ms)_ | 22.1 |
| _End-to-end TPS_ | 1103.65 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 36.79 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.7 |
| _P99_ | 21.7ms |
| _P95_ | 20.1ms |
| _P50_ | 13.0ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 144.12 tx/s |
| _Sustained TPS_ | 140.89 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 144.12 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 48.2 |
| _P99_ | 49.4ms |
| _P95_ | 49.4ms |
| _P50_ | 47.9ms |
| _Tx validation time p50 (ms)_ | 13.6 |
| _End-to-end TPS_ | 1212.50 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 40.42 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.5 |
| _P99_ | 30.8ms |
| _P95_ | 19.3ms |
| _P50_ | 12.6ms |
| _Tx validation time p50 (ms)_ | 4.4 |
| _End-to-end TPS_ | 146.59 tx/s |
| _Sustained TPS_ | 140.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 146.59 /s |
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
| _Avg. Confirmation Time (ms)_ | 91.9 |
| _P99_ | 93.7ms |
| _P95_ | 93.7ms |
| _P50_ | 92.2ms |
| _Tx validation time p50 (ms)_ | 36.1 |
| _End-to-end TPS_ | 958.30 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.30 /s |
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
| _Avg. Confirmation Time (ms)_ | 19.8 |
| _P99_ | 26.0ms |
| _P95_ | 24.9ms |
| _P50_ | 20.0ms |
| _Tx validation time p50 (ms)_ | 5.3 |
| _End-to-end TPS_ | 149.03 tx/s |
| _Sustained TPS_ | 148.40 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 101.01 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 102.1 |
| _P99_ | 104.0ms |
| _P95_ | 103.6ms |
| _P50_ | 102.0ms |
| _Tx validation time p50 (ms)_ | 36.4 |
| _End-to-end TPS_ | 844.23 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.76 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 27.5 |
| _P99_ | 37.8ms |
| _P95_ | 35.3ms |
| _P50_ | 27.0ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 107.38 tx/s |
| _Sustained TPS_ | 106.92 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 72.78 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 89.2 |
| _P99_ | 91.0ms |
| _P95_ | 90.9ms |
| _P50_ | 89.9ms |
| _Tx validation time p50 (ms)_ | 31.4 |
| _End-to-end TPS_ | 987.25 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.94 /s |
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
| _Avg. Confirmation Time (ms)_ | 25.0 |
| _P99_ | 35.5ms |
| _P95_ | 32.8ms |
| _P50_ | 24.6ms |
| _Tx validation time p50 (ms)_ | 7.0 |
| _End-to-end TPS_ | 116.96 tx/s |
| _Sustained TPS_ | 114.59 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 63 |
| _Snapshots per second_ | 81.88 /s |
| _Avg txs per snapshot_ | 1.4 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
