--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-30 10:16:03.110947059 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1411.19 | n/a | 20.8 | 21.1 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 263.65 | 266.94 | 3.7 | 4.5 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1185.71 | n/a | 24.7 | 25.1 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.1 | 209.45 | 218.80 | 4.7 | 7.2 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1154.48 | n/a | 25.5 | 25.8 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 230.04 | 228.35 | 4.3 | 5.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 1038.33 | n/a | 56.4 | 57.1 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.3 | 174.10 | 176.38 | 11.3 | 14.2 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 933.61 | n/a | 63.4 | 63.8 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 129.20 | 127.66 | 15.2 | 24.3 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1010.66 | n/a | 57.2 | 58.5 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.4 | 140.08 | 136.97 | 14.1 | 20.0 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 837.50 | n/a | 105.8 | 106.7 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.7 | 133.82 | 135.08 | 22.0 | 31.5 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 786.91 | n/a | 111.5 | 113.0 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 109.32 | 111.18 | 26.7 | 33.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 785.98 | n/a | 112.3 | 113.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.7 | 123.88 | 122.53 | 23.9 | 29.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 20.8 |
| _P99_ | 21.1ms |
| _P95_ | 21.1ms |
| _P50_ | 21.0ms |
| _Tx validation time p50 (ms)_ | 10.7 |
| _End-to-end TPS_ | 1411.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 94.08 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 177.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 3.7 |
| _P99_ | 5.1ms |
| _P95_ | 4.5ms |
| _P50_ | 3.6ms |
| _Tx validation time p50 (ms)_ | 1.3 |
| _End-to-end TPS_ | 263.65 tx/s |
| _Sustained TPS_ | 266.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 263.65 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 24.7 |
| _P99_ | 25.1ms |
| _P95_ | 25.1ms |
| _P50_ | 25.0ms |
| _Tx validation time p50 (ms)_ | 9.1 |
| _End-to-end TPS_ | 1185.71 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 79.05 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 178.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.7 |
| _P99_ | 8.0ms |
| _P95_ | 7.2ms |
| _P50_ | 4.4ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 209.45 tx/s |
| _Sustained TPS_ | 218.80 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 209.45 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 25.5 |
| _P99_ | 25.8ms |
| _P95_ | 25.8ms |
| _P50_ | 25.7ms |
| _Tx validation time p50 (ms)_ | 11.3 |
| _End-to-end TPS_ | 1154.48 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 76.97 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 176.5 |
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
| _P99_ | 6.8ms |
| _P95_ | 5.8ms |
| _P50_ | 4.0ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 230.04 tx/s |
| _Sustained TPS_ | 228.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 230.04 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 177.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 56.4 |
| _P99_ | 57.4ms |
| _P95_ | 57.1ms |
| _P50_ | 56.8ms |
| _Tx validation time p50 (ms)_ | 17.4 |
| _End-to-end TPS_ | 1038.33 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.61 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 179.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 11.3 |
| _P99_ | 21.0ms |
| _P95_ | 14.2ms |
| _P50_ | 10.5ms |
| _Tx validation time p50 (ms)_ | 3.8 |
| _End-to-end TPS_ | 174.10 tx/s |
| _Sustained TPS_ | 176.38 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 174.10 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 185.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 63.4 |
| _P99_ | 63.9ms |
| _P95_ | 63.8ms |
| _P50_ | 63.6ms |
| _Tx validation time p50 (ms)_ | 19.0 |
| _End-to-end TPS_ | 933.61 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 31.12 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 179.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 15.2 |
| _P99_ | 28.6ms |
| _P95_ | 24.3ms |
| _P50_ | 13.9ms |
| _Tx validation time p50 (ms)_ | 4.2 |
| _End-to-end TPS_ | 129.20 tx/s |
| _Sustained TPS_ | 127.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 129.20 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 187.6 |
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
| _P99_ | 58.5ms |
| _P95_ | 58.5ms |
| _P50_ | 56.8ms |
| _Tx validation time p50 (ms)_ | 26.7 |
| _End-to-end TPS_ | 1010.66 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 33.69 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 180.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.1 |
| _P99_ | 25.4ms |
| _P95_ | 20.0ms |
| _P50_ | 14.1ms |
| _Tx validation time p50 (ms)_ | 3.8 |
| _End-to-end TPS_ | 140.08 tx/s |
| _Sustained TPS_ | 136.97 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 140.08 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 105.8 |
| _P99_ | 106.7ms |
| _P95_ | 106.7ms |
| _P50_ | 106.3ms |
| _Tx validation time p50 (ms)_ | 40.3 |
| _End-to-end TPS_ | 837.50 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.61 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.0 |
| _P99_ | 35.8ms |
| _P95_ | 31.5ms |
| _P50_ | 21.9ms |
| _Tx validation time p50 (ms)_ | 5.7 |
| _End-to-end TPS_ | 133.82 tx/s |
| _Sustained TPS_ | 135.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 90.70 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 179.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 111.5 |
| _P99_ | 113.1ms |
| _P95_ | 113.0ms |
| _P50_ | 112.2ms |
| _Tx validation time p50 (ms)_ | 54.3 |
| _End-to-end TPS_ | 786.91 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 17.49 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 26.7 |
| _P99_ | 42.2ms |
| _P95_ | 33.2ms |
| _P50_ | 26.3ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 109.32 tx/s |
| _Sustained TPS_ | 111.18 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 75.31 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 185.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 112.3 |
| _P99_ | 113.3ms |
| _P95_ | 113.1ms |
| _P50_ | 112.7ms |
| _Tx validation time p50 (ms)_ | 55.3 |
| _End-to-end TPS_ | 785.98 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 17.47 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 180.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.9 |
| _P99_ | 30.8ms |
| _P95_ | 29.2ms |
| _P50_ | 23.7ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 123.88 tx/s |
| _Sustained TPS_ | 122.53 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 83.97 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 183.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
