--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-08 16:09:09.085844424 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 780.87 | n/a | 37.4 | 38.2 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 179.55 | 183.68 | 5.5 | 8.0 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 768.29 | n/a | 38.2 | 38.8 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 156.26 | 154.99 | 6.3 | 8.4 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 772.95 | n/a | 37.8 | 38.6 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 161.45 | 158.45 | 6.1 | 7.9 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 806.35 | n/a | 72.4 | 74.2 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 115.74 | 116.86 | 17.0 | 21.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 686.98 | n/a | 84.9 | 85.9 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 92.67 | 90.60 | 21.3 | 27.5 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 697.23 | n/a | 83.2 | 84.6 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 93.64 | 90.22 | 21.1 | 31.8 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 614.29 | n/a | 142.8 | 145.2 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 101.19 | 101.85 | 29.4 | 36.8 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 531.16 | n/a | 166.2 | 169.1 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 80.79 | 80.79 | 36.4 | 44.9 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 590.26 | n/a | 147.9 | 152.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 85.14 | 81.42 | 35.0 | 42.4 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 37.4 |
| _P99_ | 38.2ms |
| _P95_ | 38.2ms |
| _P50_ | 37.6ms |
| _Tx validation time p50 (ms)_ | 21.7 |
| _End-to-end TPS_ | 780.87 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 52.06 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.5 |
| _P99_ | 9.8ms |
| _P95_ | 8.0ms |
| _P50_ | 5.1ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 179.55 tx/s |
| _Sustained TPS_ | 183.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 179.55 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 38.2 |
| _P99_ | 38.9ms |
| _P95_ | 38.8ms |
| _P50_ | 38.5ms |
| _Tx validation time p50 (ms)_ | 14.2 |
| _End-to-end TPS_ | 768.29 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 51.22 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.3 |
| _P99_ | 9.7ms |
| _P95_ | 8.4ms |
| _P50_ | 6.1ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 156.26 tx/s |
| _Sustained TPS_ | 154.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 156.26 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 37.8 |
| _P99_ | 38.6ms |
| _P95_ | 38.6ms |
| _P50_ | 38.0ms |
| _Tx validation time p50 (ms)_ | 14.8 |
| _End-to-end TPS_ | 772.95 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 51.53 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.7 |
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
| _P99_ | 9.3ms |
| _P95_ | 7.9ms |
| _P50_ | 5.8ms |
| _Tx validation time p50 (ms)_ | 1.9 |
| _End-to-end TPS_ | 161.45 tx/s |
| _Sustained TPS_ | 158.45 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 161.45 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 72.4 |
| _P99_ | 74.2ms |
| _P95_ | 74.2ms |
| _P50_ | 72.8ms |
| _Tx validation time p50 (ms)_ | 29.1 |
| _End-to-end TPS_ | 806.35 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 26.88 /s |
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
| _Avg. Confirmation Time (ms)_ | 17.0 |
| _P99_ | 25.2ms |
| _P95_ | 21.8ms |
| _P50_ | 16.9ms |
| _Tx validation time p50 (ms)_ | 4.3 |
| _End-to-end TPS_ | 115.74 tx/s |
| _Sustained TPS_ | 116.86 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 115.74 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 84.9 |
| _P99_ | 86.0ms |
| _P95_ | 85.9ms |
| _P50_ | 85.4ms |
| _Tx validation time p50 (ms)_ | 31.1 |
| _End-to-end TPS_ | 686.98 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.90 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.3 |
| _P99_ | 32.2ms |
| _P95_ | 27.5ms |
| _P50_ | 20.7ms |
| _Tx validation time p50 (ms)_ | 5.6 |
| _End-to-end TPS_ | 92.67 tx/s |
| _Sustained TPS_ | 90.60 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 92.67 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 83.2 |
| _P99_ | 85.2ms |
| _P95_ | 84.6ms |
| _P50_ | 83.6ms |
| _Tx validation time p50 (ms)_ | 35.2 |
| _End-to-end TPS_ | 697.23 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.24 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.1 |
| _P99_ | 33.1ms |
| _P95_ | 31.8ms |
| _P50_ | 20.2ms |
| _Tx validation time p50 (ms)_ | 7.0 |
| _End-to-end TPS_ | 93.64 tx/s |
| _Sustained TPS_ | 90.22 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 93.64 /s |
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
| _Avg. Confirmation Time (ms)_ | 142.8 |
| _P99_ | 145.3ms |
| _P95_ | 145.2ms |
| _P50_ | 144.6ms |
| _Tx validation time p50 (ms)_ | 53.0 |
| _End-to-end TPS_ | 614.29 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.65 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 29.4 |
| _P99_ | 44.6ms |
| _P95_ | 36.8ms |
| _P50_ | 29.2ms |
| _Tx validation time p50 (ms)_ | 8.0 |
| _End-to-end TPS_ | 101.19 tx/s |
| _Sustained TPS_ | 101.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 67.46 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 177.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 166.2 |
| _P99_ | 169.2ms |
| _P95_ | 169.1ms |
| _P50_ | 166.7ms |
| _Tx validation time p50 (ms)_ | 50.3 |
| _End-to-end TPS_ | 531.16 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.80 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 36.4 |
| _P99_ | 48.4ms |
| _P95_ | 44.9ms |
| _P50_ | 36.2ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 80.79 tx/s |
| _Sustained TPS_ | 80.79 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 54.76 /s |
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
| _Avg. Confirmation Time (ms)_ | 147.9 |
| _P99_ | 152.3ms |
| _P95_ | 152.2ms |
| _P50_ | 149.1ms |
| _Tx validation time p50 (ms)_ | 48.3 |
| _End-to-end TPS_ | 590.26 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.12 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 35.0 |
| _P99_ | 45.6ms |
| _P95_ | 42.4ms |
| _P50_ | 34.9ms |
| _Tx validation time p50 (ms)_ | 9.4 |
| _End-to-end TPS_ | 85.14 tx/s |
| _Sustained TPS_ | 81.42 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 56.76 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
