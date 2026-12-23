--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-23 16:09:31.01010494 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1339.53 | n/a | 21.9 | 22.2 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 263.86 | 268.46 | 3.7 | 4.6 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1286.23 | n/a | 22.8 | 23.1 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.1 | 210.78 | 212.18 | 4.7 | 5.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1317.84 | n/a | 22.2 | 22.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 226.58 | 221.39 | 4.4 | 5.1 |
| Nodes=2, Constant, fire and forget | 60 | 0.0 | 1358.20 | n/a | 43.1 | 43.7 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.3 | 181.06 | 180.97 | 10.9 | 17.6 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 1098.81 | n/a | 53.7 | 54.4 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.4 | 133.49 | 131.05 | 14.8 | 21.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1031.91 | n/a | 57.2 | 58.0 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.4 | 137.31 | 135.06 | 14.4 | 21.6 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 942.70 | n/a | 93.5 | 95.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.6 | 150.49 | 149.95 | 19.7 | 25.0 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 920.88 | n/a | 95.7 | 97.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 115.00 | 116.19 | 25.4 | 30.9 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 956.72 | n/a | 92.1 | 93.5 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.7 | 123.08 | 120.67 | 24.1 | 30.0 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 21.9 |
| _P99_ | 22.2ms |
| _P95_ | 22.2ms |
| _P50_ | 22.1ms |
| _Tx validation time p50 (ms)_ | 8.4 |
| _End-to-end TPS_ | 1339.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 89.30 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 3.7 |
| _P99_ | 4.8ms |
| _P95_ | 4.6ms |
| _P50_ | 3.6ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 263.86 tx/s |
| _Sustained TPS_ | 268.46 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 263.86 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.2 |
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
| _P95_ | 23.1ms |
| _P50_ | 23.0ms |
| _Tx validation time p50 (ms)_ | 7.7 |
| _End-to-end TPS_ | 1286.23 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 85.75 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.7 |
| _P99_ | 10.3ms |
| _P95_ | 5.6ms |
| _P50_ | 4.4ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 210.78 tx/s |
| _Sustained TPS_ | 212.18 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 210.78 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 22.2 |
| _P99_ | 22.6ms |
| _P95_ | 22.5ms |
| _P50_ | 22.4ms |
| _Tx validation time p50 (ms)_ | 11.3 |
| _End-to-end TPS_ | 1317.84 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 87.86 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.4 |
| _P99_ | 10.8ms |
| _P95_ | 5.1ms |
| _P50_ | 4.0ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 226.58 tx/s |
| _Sustained TPS_ | 221.39 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 226.58 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 43.1 |
| _P99_ | 43.9ms |
| _P95_ | 43.7ms |
| _P50_ | 43.3ms |
| _Tx validation time p50 (ms)_ | 16.5 |
| _End-to-end TPS_ | 1358.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 45.27 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 10.9 |
| _P99_ | 19.3ms |
| _P95_ | 17.6ms |
| _P50_ | 9.7ms |
| _Tx validation time p50 (ms)_ | 3.2 |
| _End-to-end TPS_ | 181.06 tx/s |
| _Sustained TPS_ | 180.97 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 181.06 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 53.7 |
| _P99_ | 54.4ms |
| _P95_ | 54.4ms |
| _P50_ | 53.9ms |
| _Tx validation time p50 (ms)_ | 17.2 |
| _End-to-end TPS_ | 1098.81 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 36.63 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.8 |
| _P99_ | 23.9ms |
| _P95_ | 21.5ms |
| _P50_ | 13.9ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 133.49 tx/s |
| _Sustained TPS_ | 131.05 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 133.49 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 57.2 |
| _P99_ | 58.1ms |
| _P95_ | 58.0ms |
| _P50_ | 57.2ms |
| _Tx validation time p50 (ms)_ | 16.4 |
| _End-to-end TPS_ | 1031.91 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.40 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.4 |
| _P99_ | 22.7ms |
| _P95_ | 21.6ms |
| _P50_ | 14.0ms |
| _Tx validation time p50 (ms)_ | 4.9 |
| _End-to-end TPS_ | 137.31 tx/s |
| _Sustained TPS_ | 135.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 137.31 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 93.5 |
| _P99_ | 95.3ms |
| _P95_ | 95.3ms |
| _P50_ | 93.4ms |
| _Tx validation time p50 (ms)_ | 44.2 |
| _End-to-end TPS_ | 942.70 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.95 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 19.7 |
| _P99_ | 26.3ms |
| _P95_ | 25.0ms |
| _P50_ | 19.4ms |
| _Tx validation time p50 (ms)_ | 5.3 |
| _End-to-end TPS_ | 150.49 tx/s |
| _Sustained TPS_ | 149.95 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 100.33 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 95.7 |
| _P99_ | 97.6ms |
| _P95_ | 97.5ms |
| _P50_ | 95.6ms |
| _Tx validation time p50 (ms)_ | 36.6 |
| _End-to-end TPS_ | 920.88 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.46 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 25.4 |
| _P99_ | 40.0ms |
| _P95_ | 30.9ms |
| _P50_ | 25.0ms |
| _Tx validation time p50 (ms)_ | 7.4 |
| _End-to-end TPS_ | 115.00 tx/s |
| _Sustained TPS_ | 116.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 79.22 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 92.1 |
| _P99_ | 93.7ms |
| _P95_ | 93.5ms |
| _P50_ | 92.0ms |
| _Tx validation time p50 (ms)_ | 34.1 |
| _End-to-end TPS_ | 956.72 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.26 /s |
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
| _Avg. Confirmation Time (ms)_ | 24.1 |
| _P99_ | 30.7ms |
| _P95_ | 30.0ms |
| _P50_ | 24.6ms |
| _Tx validation time p50 (ms)_ | 7.5 |
| _End-to-end TPS_ | 123.08 tx/s |
| _Sustained TPS_ | 120.67 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 83.42 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
