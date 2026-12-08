--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-08 20:34:51.274022102 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.1 | 238.88 | n/a | 124.9 | 125.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 136.87 | 125.19 | 7.2 | 5.6 |
| Nodes=1, Growing, fire and forget | 30 | 0.1 | 523.76 | n/a | 56.6 | 57.1 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 127.84 | 125.12 | 7.8 | 10.9 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 990.77 | n/a | 29.6 | 30.1 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 187.39 | 182.13 | 5.3 | 6.7 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 839.55 | n/a | 69.5 | 71.3 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 135.65 | 142.84 | 14.6 | 24.5 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 430.23 | n/a | 136.9 | 138.5 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 84.12 | 77.44 | 23.5 | 69.0 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 820.35 | n/a | 71.8 | 72.4 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 100.46 | 94.30 | 19.8 | 41.6 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 840.82 | n/a | 104.2 | 106.7 |
| Nodes=3, Constant, wait for tx valid | 90 | 1.4 | 64.98 | 67.74 | 45.6 | 161.6 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 607.72 | n/a | 143.5 | 147.8 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 93.80 | 92.54 | 31.7 | 37.7 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 725.23 | n/a | 121.5 | 122.7 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 91.48 | 88.13 | 32.5 | 42.5 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 124.9 |
| _P99_ | 125.4ms |
| _P95_ | 125.4ms |
| _P50_ | 125.1ms |
| _Tx validation time p50 (ms)_ | 109.0 |
| _End-to-end TPS_ | 238.88 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.93 /s |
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
| _Avg. Confirmation Time (ms)_ | 7.2 |
| _P99_ | 65.8ms |
| _P95_ | 5.6ms |
| _P50_ | 4.2ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 136.87 tx/s |
| _Sustained TPS_ | 125.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 136.87 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 170.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 56.6 |
| _P99_ | 57.1ms |
| _P95_ | 57.1ms |
| _P50_ | 56.8ms |
| _Tx validation time p50 (ms)_ | 38.1 |
| _End-to-end TPS_ | 523.76 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 34.92 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 7.8 |
| _P99_ | 50.1ms |
| _P95_ | 10.9ms |
| _P50_ | 5.5ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 127.84 tx/s |
| _Sustained TPS_ | 125.12 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 127.84 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.6 |
| _P99_ | 30.1ms |
| _P95_ | 30.1ms |
| _P50_ | 29.8ms |
| _Tx validation time p50 (ms)_ | 14.7 |
| _End-to-end TPS_ | 990.77 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 66.05 /s |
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
| _Avg. Confirmation Time (ms)_ | 5.3 |
| _P99_ | 11.1ms |
| _P95_ | 6.7ms |
| _P50_ | 4.9ms |
| _Tx validation time p50 (ms)_ | 1.7 |
| _End-to-end TPS_ | 187.39 tx/s |
| _Sustained TPS_ | 182.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 187.39 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 69.5 |
| _P99_ | 71.3ms |
| _P95_ | 71.3ms |
| _P50_ | 69.9ms |
| _Tx validation time p50 (ms)_ | 25.1 |
| _End-to-end TPS_ | 839.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.99 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.6 |
| _P99_ | 31.8ms |
| _P95_ | 24.5ms |
| _P50_ | 13.0ms |
| _Tx validation time p50 (ms)_ | 3.5 |
| _End-to-end TPS_ | 135.65 tx/s |
| _Sustained TPS_ | 142.84 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 135.65 /s |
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
| _Avg. Confirmation Time (ms)_ | 136.9 |
| _P99_ | 138.6ms |
| _P95_ | 138.5ms |
| _P50_ | 137.3ms |
| _Tx validation time p50 (ms)_ | 80.1 |
| _End-to-end TPS_ | 430.23 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.34 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.5 |
| _P99_ | 169.3ms |
| _P95_ | 69.0ms |
| _P50_ | 16.4ms |
| _Tx validation time p50 (ms)_ | 4.8 |
| _End-to-end TPS_ | 84.12 tx/s |
| _Sustained TPS_ | 77.44 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 84.12 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 71.8 |
| _P99_ | 72.4ms |
| _P95_ | 72.4ms |
| _P50_ | 72.1ms |
| _Tx validation time p50 (ms)_ | 19.8 |
| _End-to-end TPS_ | 820.35 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.35 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 19.8 |
| _P99_ | 45.5ms |
| _P95_ | 41.6ms |
| _P50_ | 16.1ms |
| _Tx validation time p50 (ms)_ | 4.5 |
| _End-to-end TPS_ | 100.46 tx/s |
| _Sustained TPS_ | 94.30 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 100.46 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 104.2 |
| _P99_ | 106.8ms |
| _P95_ | 106.7ms |
| _P50_ | 104.7ms |
| _Tx validation time p50 (ms)_ | 51.0 |
| _End-to-end TPS_ | 840.82 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.68 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 45.6 |
| _P99_ | 190.9ms |
| _P95_ | 161.6ms |
| _P50_ | 29.1ms |
| _Tx validation time p50 (ms)_ | 7.7 |
| _End-to-end TPS_ | 64.98 tx/s |
| _Sustained TPS_ | 67.74 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 44.04 /s |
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
| _Avg. Confirmation Time (ms)_ | 143.5 |
| _P99_ | 147.9ms |
| _P95_ | 147.8ms |
| _P50_ | 145.9ms |
| _Tx validation time p50 (ms)_ | 39.5 |
| _End-to-end TPS_ | 607.72 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.50 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 31.7 |
| _P99_ | 40.5ms |
| _P95_ | 37.7ms |
| _P50_ | 31.7ms |
| _Tx validation time p50 (ms)_ | 8.2 |
| _End-to-end TPS_ | 93.80 tx/s |
| _Sustained TPS_ | 92.54 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 62.54 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 121.5 |
| _P99_ | 123.0ms |
| _P95_ | 122.7ms |
| _P50_ | 122.3ms |
| _Tx validation time p50 (ms)_ | 77.1 |
| _End-to-end TPS_ | 725.23 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 16.12 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 32.5 |
| _P99_ | 98.7ms |
| _P95_ | 42.5ms |
| _P50_ | 30.2ms |
| _Tx validation time p50 (ms)_ | 8.5 |
| _End-to-end TPS_ | 91.48 tx/s |
| _Sustained TPS_ | 88.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 62.00 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
