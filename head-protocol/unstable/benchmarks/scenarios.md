--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-04 09:06:49.219195819 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 919.26 | n/a | 32.0 | 32.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 135.22 | 136.69 | 7.3 | 9.1 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 731.51 | n/a | 40.2 | 40.8 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 121.05 | 120.56 | 8.2 | 10.5 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 768.37 | n/a | 38.3 | 38.8 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.3 | 118.92 | 121.63 | 8.3 | 11.3 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 824.36 | n/a | 71.0 | 71.8 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.6 | 100.85 | 97.87 | 19.6 | 30.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 587.12 | n/a | 100.1 | 102.0 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.7 | 87.70 | 85.59 | 22.5 | 31.8 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 748.41 | n/a | 78.2 | 79.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.6 | 95.33 | 93.63 | 20.8 | 26.0 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 686.97 | n/a | 128.0 | 129.8 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 101.57 | 101.60 | 29.3 | 35.5 |
| Nodes=3, Growing, fire and forget | 90 | 0.2 | 596.20 | n/a | 149.0 | 150.4 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.1 | 78.94 | 78.95 | 37.7 | 42.8 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 670.39 | n/a | 131.5 | 133.3 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.1 | 84.88 | 82.97 | 34.9 | 41.9 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 32.0 |
| _P99_ | 32.4ms |
| _P95_ | 32.4ms |
| _P50_ | 32.2ms |
| _Tx validation time p50 (ms)_ | 12.3 |
| _End-to-end TPS_ | 919.26 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 61.28 /s |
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
| _Avg. Confirmation Time (ms)_ | 7.3 |
| _P99_ | 10.0ms |
| _P95_ | 9.1ms |
| _P50_ | 6.9ms |
| _Tx validation time p50 (ms)_ | 2.5 |
| _End-to-end TPS_ | 135.22 tx/s |
| _Sustained TPS_ | 136.69 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 135.22 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 40.2 |
| _P99_ | 40.8ms |
| _P95_ | 40.8ms |
| _P50_ | 40.6ms |
| _Tx validation time p50 (ms)_ | 14.1 |
| _End-to-end TPS_ | 731.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 48.77 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 177.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 8.2 |
| _P99_ | 11.0ms |
| _P95_ | 10.5ms |
| _P50_ | 7.8ms |
| _Tx validation time p50 (ms)_ | 2.5 |
| _End-to-end TPS_ | 121.05 tx/s |
| _Sustained TPS_ | 120.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 121.05 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 38.3 |
| _P99_ | 38.9ms |
| _P95_ | 38.8ms |
| _P50_ | 38.6ms |
| _Tx validation time p50 (ms)_ | 13.2 |
| _End-to-end TPS_ | 768.37 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 51.22 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 8.3 |
| _P99_ | 15.7ms |
| _P95_ | 11.3ms |
| _P50_ | 7.8ms |
| _Tx validation time p50 (ms)_ | 2.6 |
| _End-to-end TPS_ | 118.92 tx/s |
| _Sustained TPS_ | 121.63 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 118.92 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 71.0 |
| _P99_ | 72.2ms |
| _P95_ | 71.8ms |
| _P50_ | 71.3ms |
| _Tx validation time p50 (ms)_ | 25.0 |
| _End-to-end TPS_ | 824.36 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.48 /s |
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
| _Avg. Confirmation Time (ms)_ | 19.6 |
| _P99_ | 47.5ms |
| _P95_ | 30.8ms |
| _P50_ | 17.5ms |
| _Tx validation time p50 (ms)_ | 4.7 |
| _End-to-end TPS_ | 100.85 tx/s |
| _Sustained TPS_ | 97.87 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 100.85 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 100.1 |
| _P99_ | 102.0ms |
| _P95_ | 102.0ms |
| _P50_ | 100.8ms |
| _Tx validation time p50 (ms)_ | 29.5 |
| _End-to-end TPS_ | 587.12 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.57 /s |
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
| _Avg. Confirmation Time (ms)_ | 22.5 |
| _P99_ | 37.1ms |
| _P95_ | 31.8ms |
| _P50_ | 21.8ms |
| _Tx validation time p50 (ms)_ | 6.4 |
| _End-to-end TPS_ | 87.70 tx/s |
| _Sustained TPS_ | 85.59 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 87.70 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 78.2 |
| _P99_ | 79.6ms |
| _P95_ | 79.2ms |
| _P50_ | 78.6ms |
| _Tx validation time p50 (ms)_ | 24.7 |
| _End-to-end TPS_ | 748.41 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.95 /s |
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
| _Avg. Confirmation Time (ms)_ | 20.8 |
| _P99_ | 33.0ms |
| _P95_ | 26.0ms |
| _P50_ | 20.3ms |
| _Tx validation time p50 (ms)_ | 6.0 |
| _End-to-end TPS_ | 95.33 tx/s |
| _Sustained TPS_ | 93.63 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 95.33 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 128.0 |
| _P99_ | 130.0ms |
| _P95_ | 129.8ms |
| _P50_ | 127.8ms |
| _Tx validation time p50 (ms)_ | 51.9 |
| _End-to-end TPS_ | 686.97 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.27 /s |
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
| _Avg. Confirmation Time (ms)_ | 29.3 |
| _P99_ | 36.2ms |
| _P95_ | 35.5ms |
| _P50_ | 29.0ms |
| _Tx validation time p50 (ms)_ | 8.5 |
| _End-to-end TPS_ | 101.57 tx/s |
| _Sustained TPS_ | 101.60 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 67.72 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 149.0 |
| _P99_ | 150.5ms |
| _P95_ | 150.4ms |
| _P50_ | 149.9ms |
| _Tx validation time p50 (ms)_ | 44.0 |
| _End-to-end TPS_ | 596.20 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.25 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 37.7 |
| _P99_ | 44.7ms |
| _P95_ | 42.8ms |
| _P50_ | 37.4ms |
| _Tx validation time p50 (ms)_ | 11.2 |
| _End-to-end TPS_ | 78.94 tx/s |
| _Sustained TPS_ | 78.95 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 52.63 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 131.5 |
| _P99_ | 133.4ms |
| _P95_ | 133.3ms |
| _P50_ | 131.9ms |
| _Tx validation time p50 (ms)_ | 63.7 |
| _End-to-end TPS_ | 670.39 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.90 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.9 |
| _P99_ | 44.0ms |
| _P95_ | 41.9ms |
| _P50_ | 34.8ms |
| _Tx validation time p50 (ms)_ | 9.5 |
| _End-to-end TPS_ | 84.88 tx/s |
| _Sustained TPS_ | 82.97 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 57.53 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
