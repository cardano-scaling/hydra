--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 22:13:00.904669267 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1172.63 | n/a | 25.1 | 25.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 245.46 | 260.65 | 4.0 | 5.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1286.35 | n/a | 22.9 | 23.2 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.1 | 203.59 | 215.05 | 4.9 | 6.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1196.98 | n/a | 24.5 | 24.9 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 133.45 | 125.20 | 7.4 | 9.5 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 973.52 | n/a | 60.3 | 60.8 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 141.31 | 144.90 | 13.9 | 22.5 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 1112.57 | n/a | 52.5 | 53.7 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 132.40 | 128.47 | 14.8 | 20.7 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1118.61 | n/a | 52.0 | 52.8 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.4 | 145.86 | 141.34 | 13.5 | 19.9 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 958.88 | n/a | 91.7 | 93.6 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.7 | 123.20 | 123.92 | 23.7 | 31.7 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 882.07 | n/a | 99.4 | 101.7 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.9 | 102.86 | 102.38 | 28.7 | 37.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 1053.49 | n/a | 83.5 | 85.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.8 | 116.85 | 115.17 | 25.4 | 33.0 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 25.1 |
| _P99_ | 25.4ms |
| _P95_ | 25.4ms |
| _P50_ | 25.2ms |
| _Tx validation time p50 (ms)_ | 13.2 |
| _End-to-end TPS_ | 1172.63 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 78.18 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.0 |
| _P99_ | 8.1ms |
| _P95_ | 5.3ms |
| _P50_ | 3.7ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 245.46 tx/s |
| _Sustained TPS_ | 260.65 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 245.46 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 22.9 |
| _P99_ | 23.2ms |
| _P95_ | 23.2ms |
| _P50_ | 23.0ms |
| _Tx validation time p50 (ms)_ | 9.6 |
| _End-to-end TPS_ | 1286.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 85.76 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.9 |
| _P99_ | 10.9ms |
| _P95_ | 6.6ms |
| _P50_ | 4.5ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 203.59 tx/s |
| _Sustained TPS_ | 215.05 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 203.59 /s |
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
| _Avg. Confirmation Time (ms)_ | 24.5 |
| _P99_ | 24.9ms |
| _P95_ | 24.9ms |
| _P50_ | 24.7ms |
| _Tx validation time p50 (ms)_ | 9.3 |
| _End-to-end TPS_ | 1196.98 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 79.80 /s |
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
| _Avg. Confirmation Time (ms)_ | 7.4 |
| _P99_ | 52.0ms |
| _P95_ | 9.5ms |
| _P50_ | 4.8ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 133.45 tx/s |
| _Sustained TPS_ | 125.20 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 133.45 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 60.3 |
| _P99_ | 61.1ms |
| _P95_ | 60.8ms |
| _P50_ | 60.5ms |
| _Tx validation time p50 (ms)_ | 18.3 |
| _End-to-end TPS_ | 973.52 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 32.45 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.9 |
| _P99_ | 24.9ms |
| _P95_ | 22.5ms |
| _P50_ | 12.7ms |
| _Tx validation time p50 (ms)_ | 4.1 |
| _End-to-end TPS_ | 141.31 tx/s |
| _Sustained TPS_ | 144.90 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 141.31 /s |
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
| _Avg. Confirmation Time (ms)_ | 52.5 |
| _P99_ | 53.8ms |
| _P95_ | 53.7ms |
| _P50_ | 52.8ms |
| _Tx validation time p50 (ms)_ | 17.3 |
| _End-to-end TPS_ | 1112.57 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 37.09 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.8 |
| _P99_ | 24.9ms |
| _P95_ | 20.7ms |
| _P50_ | 13.9ms |
| _Tx validation time p50 (ms)_ | 4.0 |
| _End-to-end TPS_ | 132.40 tx/s |
| _Sustained TPS_ | 128.47 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 132.40 /s |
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
| _Avg. Confirmation Time (ms)_ | 52.0 |
| _P99_ | 53.2ms |
| _P95_ | 52.8ms |
| _P50_ | 52.3ms |
| _Tx validation time p50 (ms)_ | 20.3 |
| _End-to-end TPS_ | 1118.61 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 37.29 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.5 |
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
| _P99_ | 22.4ms |
| _P95_ | 19.9ms |
| _P50_ | 13.0ms |
| _Tx validation time p50 (ms)_ | 3.4 |
| _End-to-end TPS_ | 145.86 tx/s |
| _Sustained TPS_ | 141.34 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 145.86 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 91.7 |
| _P99_ | 93.7ms |
| _P95_ | 93.6ms |
| _P50_ | 91.5ms |
| _Tx validation time p50 (ms)_ | 28.3 |
| _End-to-end TPS_ | 958.88 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.31 /s |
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
| _Avg. Confirmation Time (ms)_ | 23.7 |
| _P99_ | 38.1ms |
| _P95_ | 31.7ms |
| _P50_ | 22.7ms |
| _Tx validation time p50 (ms)_ | 6.8 |
| _End-to-end TPS_ | 123.20 tx/s |
| _Sustained TPS_ | 123.92 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 84.87 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 99.4 |
| _P99_ | 101.8ms |
| _P95_ | 101.7ms |
| _P50_ | 99.2ms |
| _Tx validation time p50 (ms)_ | 47.5 |
| _End-to-end TPS_ | 882.07 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.60 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 175.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.7 |
| _P99_ | 41.6ms |
| _P95_ | 37.2ms |
| _P50_ | 28.1ms |
| _Tx validation time p50 (ms)_ | 8.0 |
| _End-to-end TPS_ | 102.86 tx/s |
| _Sustained TPS_ | 102.38 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 69.72 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 83.5 |
| _P99_ | 85.3ms |
| _P95_ | 85.2ms |
| _P50_ | 84.1ms |
| _Tx validation time p50 (ms)_ | 35.0 |
| _End-to-end TPS_ | 1053.49 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.41 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 25.4 |
| _P99_ | 38.3ms |
| _P95_ | 33.0ms |
| _P50_ | 24.5ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 116.85 tx/s |
| _Sustained TPS_ | 115.17 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 79.20 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
