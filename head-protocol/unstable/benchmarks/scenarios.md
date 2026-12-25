--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-25 09:29:33.318944368 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 917.56 | n/a | 32.0 | 32.4 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.2 | 144.91 | 146.46 | 6.8 | 8.6 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 894.64 | n/a | 32.6 | 33.3 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 127.37 | 127.33 | 7.8 | 10.0 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 844.80 | n/a | 34.8 | 35.3 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 124.49 | 130.01 | 8.0 | 14.2 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 745.25 | n/a | 78.5 | 79.3 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.5 | 118.73 | 118.19 | 16.6 | 22.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 747.65 | n/a | 78.9 | 80.0 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.6 | 96.02 | 96.59 | 20.6 | 26.6 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 837.48 | n/a | 70.1 | 71.4 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.7 | 91.06 | 89.52 | 21.7 | 29.8 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 681.68 | n/a | 129.2 | 131.7 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.9 | 102.70 | 103.00 | 28.9 | 35.3 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 601.12 | n/a | 146.3 | 149.4 |
| Nodes=3, Growing, wait for tx valid | 90 | 1.0 | 86.07 | 85.90 | 34.1 | 40.1 |
| Nodes=3, Mixed, fire and forget | 90 | 0.2 | 592.55 | n/a | 149.1 | 150.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 1.0 | 86.29 | 84.93 | 34.3 | 42.2 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 32.0 |
| _P99_ | 32.5ms |
| _P95_ | 32.4ms |
| _P50_ | 32.3ms |
| _Tx validation time p50 (ms)_ | 13.5 |
| _End-to-end TPS_ | 917.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 61.17 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 6.8 |
| _P99_ | 10.7ms |
| _P95_ | 8.6ms |
| _P50_ | 6.6ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 144.91 tx/s |
| _Sustained TPS_ | 146.46 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 144.91 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 32.6 |
| _P99_ | 33.3ms |
| _P95_ | 33.3ms |
| _P50_ | 32.9ms |
| _Tx validation time p50 (ms)_ | 11.7 |
| _End-to-end TPS_ | 894.64 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 59.64 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 7.8 |
| _P99_ | 10.7ms |
| _P95_ | 10.0ms |
| _P50_ | 7.5ms |
| _Tx validation time p50 (ms)_ | 2.3 |
| _End-to-end TPS_ | 127.37 tx/s |
| _Sustained TPS_ | 127.33 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 127.37 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 176.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 34.8 |
| _P99_ | 35.3ms |
| _P95_ | 35.3ms |
| _P50_ | 35.0ms |
| _Tx validation time p50 (ms)_ | 12.7 |
| _End-to-end TPS_ | 844.80 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 56.32 /s |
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
| _Avg. Confirmation Time (ms)_ | 8.0 |
| _P99_ | 15.7ms |
| _P95_ | 14.2ms |
| _P50_ | 7.2ms |
| _Tx validation time p50 (ms)_ | 2.4 |
| _End-to-end TPS_ | 124.49 tx/s |
| _Sustained TPS_ | 130.01 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 124.49 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 78.5 |
| _P99_ | 79.8ms |
| _P95_ | 79.3ms |
| _P50_ | 79.0ms |
| _Tx validation time p50 (ms)_ | 25.9 |
| _End-to-end TPS_ | 745.25 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.84 /s |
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
| _Avg. Confirmation Time (ms)_ | 16.6 |
| _P99_ | 26.3ms |
| _P95_ | 22.8ms |
| _P50_ | 15.6ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 118.73 tx/s |
| _Sustained TPS_ | 118.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 118.73 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 78.9 |
| _P99_ | 80.1ms |
| _P95_ | 80.0ms |
| _P50_ | 79.3ms |
| _Tx validation time p50 (ms)_ | 29.3 |
| _End-to-end TPS_ | 747.65 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 24.92 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.6 |
| _P99_ | 33.3ms |
| _P95_ | 26.6ms |
| _P50_ | 20.2ms |
| _Tx validation time p50 (ms)_ | 5.6 |
| _End-to-end TPS_ | 96.02 tx/s |
| _Sustained TPS_ | 96.59 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 96.02 /s |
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
| _Avg. Confirmation Time (ms)_ | 70.1 |
| _P99_ | 71.5ms |
| _P95_ | 71.4ms |
| _P50_ | 70.4ms |
| _Tx validation time p50 (ms)_ | 26.3 |
| _End-to-end TPS_ | 837.48 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 27.92 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 21.7 |
| _P99_ | 34.8ms |
| _P95_ | 29.8ms |
| _P50_ | 21.0ms |
| _Tx validation time p50 (ms)_ | 5.9 |
| _End-to-end TPS_ | 91.06 tx/s |
| _Sustained TPS_ | 89.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 91.06 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 129.2 |
| _P99_ | 131.8ms |
| _P95_ | 131.7ms |
| _P50_ | 128.7ms |
| _Tx validation time p50 (ms)_ | 47.5 |
| _End-to-end TPS_ | 681.68 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 15.15 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 175.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.9 |
| _P99_ | 36.6ms |
| _P95_ | 35.3ms |
| _P50_ | 28.4ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 102.70 tx/s |
| _Sustained TPS_ | 103.00 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 68.47 /s |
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
| _Avg. Confirmation Time (ms)_ | 146.3 |
| _P99_ | 149.5ms |
| _P95_ | 149.4ms |
| _P50_ | 147.1ms |
| _Tx validation time p50 (ms)_ | 85.9 |
| _End-to-end TPS_ | 601.12 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.36 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 178.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.1 |
| _P99_ | 45.3ms |
| _P95_ | 40.1ms |
| _P50_ | 33.9ms |
| _Tx validation time p50 (ms)_ | 10.3 |
| _End-to-end TPS_ | 86.07 tx/s |
| _Sustained TPS_ | 85.90 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 58.34 /s |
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
| _Avg. Confirmation Time (ms)_ | 149.1 |
| _P99_ | 150.4ms |
| _P95_ | 150.2ms |
| _P50_ | 149.5ms |
| _Tx validation time p50 (ms)_ | 52.0 |
| _End-to-end TPS_ | 592.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 13.17 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 34.3 |
| _P99_ | 43.8ms |
| _P95_ | 42.2ms |
| _P50_ | 34.0ms |
| _Tx validation time p50 (ms)_ | 9.6 |
| _End-to-end TPS_ | 86.29 tx/s |
| _Sustained TPS_ | 84.93 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 58.49 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
