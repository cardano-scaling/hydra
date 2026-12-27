--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-27 10:38:45.546573982 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 769.11 | n/a | 38.0 | 38.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 187.00 | 188.57 | 5.3 | 6.3 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 780.68 | n/a | 37.4 | 38.2 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 151.38 | 149.94 | 6.5 | 7.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 742.01 | n/a | 39.5 | 40.2 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 169.67 | 169.12 | 5.8 | 7.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 675.57 | n/a | 86.5 | 87.9 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 116.16 | 113.77 | 16.9 | 26.0 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 662.28 | n/a | 88.0 | 90.3 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 91.55 | 89.99 | 21.6 | 29.0 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 759.31 | n/a | 77.1 | 78.1 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 95.17 | 91.88 | 20.8 | 29.5 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 609.17 | n/a | 141.8 | 145.3 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 96.80 | 95.06 | 30.4 | 42.2 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 587.22 | n/a | 147.0 | 152.9 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.2 | 73.81 | 76.23 | 39.1 | 49.4 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 579.44 | n/a | 149.4 | 153.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 83.54 | 82.49 | 35.6 | 42.4 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 38.0 |
| _P99_ | 38.8ms |
| _P95_ | 38.8ms |
| _P50_ | 38.3ms |
| _Tx validation time p50 (ms)_ | 16.5 |
| _End-to-end TPS_ | 769.11 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 51.27 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.3 |
| _P99_ | 6.7ms |
| _P95_ | 6.3ms |
| _P50_ | 5.2ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 187.00 tx/s |
| _Sustained TPS_ | 188.57 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 187.00 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 37.4 |
| _P99_ | 38.3ms |
| _P95_ | 38.2ms |
| _P50_ | 37.7ms |
| _Tx validation time p50 (ms)_ | 10.8 |
| _End-to-end TPS_ | 780.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 52.05 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.5 |
| _P99_ | 14.1ms |
| _P95_ | 7.6ms |
| _P50_ | 6.2ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 151.38 tx/s |
| _Sustained TPS_ | 149.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 151.38 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 39.5 |
| _P99_ | 40.2ms |
| _P95_ | 40.2ms |
| _P50_ | 39.8ms |
| _Tx validation time p50 (ms)_ | 16.0 |
| _End-to-end TPS_ | 742.01 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 49.47 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.8 |
| _P99_ | 7.8ms |
| _P95_ | 7.4ms |
| _P50_ | 5.7ms |
| _Tx validation time p50 (ms)_ | 1.8 |
| _End-to-end TPS_ | 169.67 tx/s |
| _Sustained TPS_ | 169.12 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 169.67 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 86.5 |
| _P99_ | 88.3ms |
| _P95_ | 87.9ms |
| _P50_ | 87.2ms |
| _Tx validation time p50 (ms)_ | 27.1 |
| _End-to-end TPS_ | 675.57 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.52 /s |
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
| _Avg. Confirmation Time (ms)_ | 16.9 |
| _P99_ | 31.4ms |
| _P95_ | 26.0ms |
| _P50_ | 16.1ms |
| _Tx validation time p50 (ms)_ | 5.1 |
| _End-to-end TPS_ | 116.16 tx/s |
| _Sustained TPS_ | 113.77 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 116.16 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 88.0 |
| _P99_ | 90.4ms |
| _P95_ | 90.3ms |
| _P50_ | 88.5ms |
| _Tx validation time p50 (ms)_ | 32.6 |
| _End-to-end TPS_ | 662.28 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 22.08 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.6 |
| _P99_ | 32.4ms |
| _P95_ | 29.0ms |
| _P50_ | 20.9ms |
| _Tx validation time p50 (ms)_ | 6.1 |
| _End-to-end TPS_ | 91.55 tx/s |
| _Sustained TPS_ | 89.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 91.55 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 77.1 |
| _P99_ | 78.2ms |
| _P95_ | 78.1ms |
| _P50_ | 77.6ms |
| _Tx validation time p50 (ms)_ | 34.1 |
| _End-to-end TPS_ | 759.31 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.31 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.8 |
| _P99_ | 32.2ms |
| _P95_ | 29.5ms |
| _P50_ | 20.6ms |
| _Tx validation time p50 (ms)_ | 6.8 |
| _End-to-end TPS_ | 95.17 tx/s |
| _Sustained TPS_ | 91.88 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 95.17 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 141.8 |
| _P99_ | 145.7ms |
| _P95_ | 145.3ms |
| _P50_ | 144.6ms |
| _Tx validation time p50 (ms)_ | 70.6 |
| _End-to-end TPS_ | 609.17 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.54 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 177.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.4 |
| _P99_ | 45.4ms |
| _P95_ | 42.2ms |
| _P50_ | 29.2ms |
| _Tx validation time p50 (ms)_ | 8.1 |
| _End-to-end TPS_ | 96.80 tx/s |
| _Sustained TPS_ | 95.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 66.69 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 147.0 |
| _P99_ | 153.0ms |
| _P95_ | 152.9ms |
| _P50_ | 147.2ms |
| _Tx validation time p50 (ms)_ | 54.7 |
| _End-to-end TPS_ | 587.22 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.05 /s |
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
| _Avg. Confirmation Time (ms)_ | 39.1 |
| _P99_ | 53.8ms |
| _P95_ | 49.4ms |
| _P50_ | 39.0ms |
| _Tx validation time p50 (ms)_ | 10.5 |
| _End-to-end TPS_ | 73.81 tx/s |
| _Sustained TPS_ | 76.23 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 50.85 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 149.4 |
| _P99_ | 153.2ms |
| _P95_ | 153.1ms |
| _P50_ | 152.1ms |
| _Tx validation time p50 (ms)_ | 71.8 |
| _End-to-end TPS_ | 579.44 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.88 /s |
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
| _Avg. Confirmation Time (ms)_ | 35.6 |
| _P99_ | 43.6ms |
| _P95_ | 42.4ms |
| _P50_ | 35.6ms |
| _Tx validation time p50 (ms)_ | 9.9 |
| _End-to-end TPS_ | 83.54 tx/s |
| _Sustained TPS_ | 82.49 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 55.69 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
