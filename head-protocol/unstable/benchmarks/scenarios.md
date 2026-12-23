--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-23 11:56:26.554080191 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 846.14 | n/a | 34.5 | 35.2 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 188.14 | 187.88 | 5.3 | 6.4 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 839.64 | n/a | 34.9 | 35.6 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 150.82 | 154.93 | 6.6 | 8.8 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 694.37 | n/a | 42.0 | 43.0 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 173.32 | 171.79 | 5.7 | 6.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 798.44 | n/a | 73.7 | 74.4 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 117.78 | 116.27 | 16.7 | 25.4 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 626.84 | n/a | 93.1 | 94.8 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 93.25 | 91.67 | 21.2 | 27.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 644.35 | n/a | 91.2 | 92.9 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 95.71 | 93.08 | 20.7 | 25.4 |
| Nodes=3, Constant, fire and forget | 90 | 0.2 | 575.24 | n/a | 152.2 | 156.1 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 102.50 | 102.01 | 28.8 | 36.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 530.70 | n/a | 166.1 | 168.8 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 83.49 | 83.55 | 35.5 | 45.6 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 567.91 | n/a | 154.6 | 156.4 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 89.74 | 86.49 | 33.2 | 40.6 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.5 |
| _P99_ | 35.3ms |
| _P95_ | 35.2ms |
| _P50_ | 34.7ms |
| _Tx validation time p50 (ms)_ | 14.3 |
| _End-to-end TPS_ | 846.14 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.41 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.3 |
| _P99_ | 7.4ms |
| _P95_ | 6.4ms |
| _P50_ | 5.1ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 188.14 tx/s |
| _Sustained TPS_ | 187.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 188.14 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.9 |
| _P99_ | 35.6ms |
| _P95_ | 35.6ms |
| _P50_ | 35.2ms |
| _Tx validation time p50 (ms)_ | 11.2 |
| _End-to-end TPS_ | 839.64 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 55.98 /s |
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
| _Avg. Confirmation Time (ms)_ | 6.6 |
| _P99_ | 10.3ms |
| _P95_ | 8.8ms |
| _P50_ | 6.2ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 150.82 tx/s |
| _Sustained TPS_ | 154.93 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 150.82 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 42.0 |
| _P99_ | 43.0ms |
| _P95_ | 43.0ms |
| _P50_ | 42.5ms |
| _Tx validation time p50 (ms)_ | 11.0 |
| _End-to-end TPS_ | 694.37 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 46.29 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.7 |
| _P99_ | 7.0ms |
| _P95_ | 6.8ms |
| _P50_ | 5.5ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 173.32 tx/s |
| _Sustained TPS_ | 171.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 173.32 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 73.7 |
| _P99_ | 74.5ms |
| _P95_ | 74.4ms |
| _P50_ | 74.1ms |
| _Tx validation time p50 (ms)_ | 29.3 |
| _End-to-end TPS_ | 798.44 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.61 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.7 |
| _P99_ | 27.5ms |
| _P95_ | 25.4ms |
| _P50_ | 16.4ms |
| _Tx validation time p50 (ms)_ | 5.0 |
| _End-to-end TPS_ | 117.78 tx/s |
| _Sustained TPS_ | 116.27 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 117.78 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 93.1 |
| _P99_ | 95.2ms |
| _P95_ | 94.8ms |
| _P50_ | 93.6ms |
| _Tx validation time p50 (ms)_ | 27.2 |
| _End-to-end TPS_ | 626.84 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.89 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.2 |
| _P99_ | 32.5ms |
| _P95_ | 27.5ms |
| _P50_ | 20.7ms |
| _Tx validation time p50 (ms)_ | 7.2 |
| _End-to-end TPS_ | 93.25 tx/s |
| _Sustained TPS_ | 91.67 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 93.25 /s |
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
| _Avg. Confirmation Time (ms)_ | 91.2 |
| _P99_ | 92.9ms |
| _P95_ | 92.9ms |
| _P50_ | 91.5ms |
| _Tx validation time p50 (ms)_ | 28.6 |
| _End-to-end TPS_ | 644.35 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.48 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.7 |
| _P99_ | 31.4ms |
| _P95_ | 25.4ms |
| _P50_ | 20.9ms |
| _Tx validation time p50 (ms)_ | 5.4 |
| _End-to-end TPS_ | 95.71 tx/s |
| _Sustained TPS_ | 93.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 95.71 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 152.2 |
| _P99_ | 156.2ms |
| _P95_ | 156.1ms |
| _P50_ | 152.0ms |
| _Tx validation time p50 (ms)_ | 65.2 |
| _End-to-end TPS_ | 575.24 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.78 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.8 |
| _P99_ | 39.3ms |
| _P95_ | 36.8ms |
| _P50_ | 28.0ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 102.50 tx/s |
| _Sustained TPS_ | 102.01 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 69.47 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 166.1 |
| _P99_ | 168.9ms |
| _P95_ | 168.8ms |
| _P50_ | 168.0ms |
| _Tx validation time p50 (ms)_ | 53.4 |
| _End-to-end TPS_ | 530.70 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.79 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 35.5 |
| _P99_ | 51.6ms |
| _P95_ | 45.6ms |
| _P50_ | 35.3ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 83.49 tx/s |
| _Sustained TPS_ | 83.55 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 56.59 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 154.6 |
| _P99_ | 156.7ms |
| _P95_ | 156.4ms |
| _P50_ | 155.1ms |
| _Tx validation time p50 (ms)_ | 63.8 |
| _End-to-end TPS_ | 567.91 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.62 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 33.2 |
| _P99_ | 42.8ms |
| _P95_ | 40.6ms |
| _P50_ | 33.0ms |
| _Tx validation time p50 (ms)_ | 9.5 |
| _End-to-end TPS_ | 89.74 tx/s |
| _Sustained TPS_ | 86.49 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 59.83 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
