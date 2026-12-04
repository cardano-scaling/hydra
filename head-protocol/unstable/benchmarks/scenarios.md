--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-04 16:17:37.902608221 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 636.32 | n/a | 45.9 | 46.6 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.3 | 105.11 | 102.84 | 9.4 | 16.6 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 649.18 | n/a | 45.5 | 46.0 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.3 | 116.61 | 120.49 | 8.5 | 13.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 856.28 | n/a | 34.3 | 34.8 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.3 | 104.73 | 96.42 | 9.5 | 25.2 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 861.37 | n/a | 66.6 | 68.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.7 | 87.39 | 87.93 | 22.7 | 38.9 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 753.15 | n/a | 76.8 | 78.7 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.8 | 70.81 | 71.20 | 28.0 | 44.1 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 590.40 | n/a | 100.0 | 101.4 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.8 | 72.21 | 71.31 | 27.4 | 43.2 |
| Nodes=3, Constant, fire and forget | 90 | 0.2 | 562.88 | n/a | 155.7 | 158.8 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.4 | 62.42 | 62.24 | 46.7 | 64.9 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 603.81 | n/a | 146.1 | 148.8 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.4 | 66.01 | 66.67 | 44.5 | 59.4 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 603.77 | n/a | 143.5 | 148.0 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.4 | 65.67 | 63.74 | 44.9 | 60.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 45.9 |
| _P99_ | 46.8ms |
| _P95_ | 46.6ms |
| _P50_ | 46.4ms |
| _Tx validation time p50 (ms)_ | 14.4 |
| _End-to-end TPS_ | 636.32 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 42.42 /s |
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
| _Avg. Confirmation Time (ms)_ | 9.4 |
| _P99_ | 18.9ms |
| _P95_ | 16.6ms |
| _P50_ | 8.3ms |
| _Tx validation time p50 (ms)_ | 3.0 |
| _End-to-end TPS_ | 105.11 tx/s |
| _Sustained TPS_ | 102.84 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 105.11 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 45.5 |
| _P99_ | 46.0ms |
| _P95_ | 46.0ms |
| _P50_ | 45.8ms |
| _Tx validation time p50 (ms)_ | 21.1 |
| _End-to-end TPS_ | 649.18 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 43.28 /s |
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
| _Avg. Confirmation Time (ms)_ | 8.5 |
| _P99_ | 18.0ms |
| _P95_ | 13.6ms |
| _P50_ | 7.7ms |
| _Tx validation time p50 (ms)_ | 2.2 |
| _End-to-end TPS_ | 116.61 tx/s |
| _Sustained TPS_ | 120.49 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 116.61 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 177.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.3 |
| _P99_ | 34.9ms |
| _P95_ | 34.8ms |
| _P50_ | 34.6ms |
| _Tx validation time p50 (ms)_ | 10.4 |
| _End-to-end TPS_ | 856.28 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 57.09 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 9.5 |
| _P99_ | 25.9ms |
| _P95_ | 25.2ms |
| _P50_ | 7.2ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 104.73 tx/s |
| _Sustained TPS_ | 96.42 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 104.73 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 66.6 |
| _P99_ | 68.8ms |
| _P95_ | 68.6ms |
| _P50_ | 67.4ms |
| _Tx validation time p50 (ms)_ | 29.8 |
| _End-to-end TPS_ | 861.37 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 28.71 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.7 |
| _P99_ | 48.5ms |
| _P95_ | 38.9ms |
| _P50_ | 20.4ms |
| _Tx validation time p50 (ms)_ | 5.2 |
| _End-to-end TPS_ | 87.39 tx/s |
| _Sustained TPS_ | 87.93 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 87.39 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 76.8 |
| _P99_ | 78.8ms |
| _P95_ | 78.7ms |
| _P50_ | 77.1ms |
| _Tx validation time p50 (ms)_ | 37.9 |
| _End-to-end TPS_ | 753.15 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.11 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.0 |
| _P99_ | 51.3ms |
| _P95_ | 44.1ms |
| _P50_ | 26.6ms |
| _Tx validation time p50 (ms)_ | 6.3 |
| _End-to-end TPS_ | 70.81 tx/s |
| _Sustained TPS_ | 71.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 70.81 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 100.0 |
| _P99_ | 101.4ms |
| _P95_ | 101.4ms |
| _P50_ | 100.5ms |
| _Tx validation time p50 (ms)_ | 28.0 |
| _End-to-end TPS_ | 590.40 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.68 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 27.4 |
| _P99_ | 45.0ms |
| _P95_ | 43.2ms |
| _P50_ | 25.9ms |
| _Tx validation time p50 (ms)_ | 9.0 |
| _End-to-end TPS_ | 72.21 tx/s |
| _Sustained TPS_ | 71.31 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 72.21 /s |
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
| _Avg. Confirmation Time (ms)_ | 155.7 |
| _P99_ | 159.0ms |
| _P95_ | 158.8ms |
| _P50_ | 158.1ms |
| _Tx validation time p50 (ms)_ | 66.6 |
| _End-to-end TPS_ | 562.88 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.51 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 46.7 |
| _P99_ | 75.4ms |
| _P95_ | 64.9ms |
| _P50_ | 44.7ms |
| _Tx validation time p50 (ms)_ | 12.1 |
| _End-to-end TPS_ | 62.42 tx/s |
| _Sustained TPS_ | 62.24 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 43.00 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 146.1 |
| _P99_ | 148.9ms |
| _P95_ | 148.8ms |
| _P50_ | 146.2ms |
| _Tx validation time p50 (ms)_ | 60.7 |
| _End-to-end TPS_ | 603.81 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.42 /s |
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
| _Avg. Confirmation Time (ms)_ | 44.5 |
| _P99_ | 67.1ms |
| _P95_ | 59.4ms |
| _P50_ | 43.1ms |
| _Tx validation time p50 (ms)_ | 12.2 |
| _End-to-end TPS_ | 66.01 tx/s |
| _Sustained TPS_ | 66.67 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 44.74 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 143.5 |
| _P99_ | 148.2ms |
| _P95_ | 148.0ms |
| _P50_ | 146.2ms |
| _Tx validation time p50 (ms)_ | 47.7 |
| _End-to-end TPS_ | 603.77 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.42 /s |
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
| _Avg. Confirmation Time (ms)_ | 44.9 |
| _P99_ | 63.2ms |
| _P95_ | 60.2ms |
| _P50_ | 44.3ms |
| _Tx validation time p50 (ms)_ | 11.9 |
| _End-to-end TPS_ | 65.67 tx/s |
| _Sustained TPS_ | 63.74 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 44.51 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
