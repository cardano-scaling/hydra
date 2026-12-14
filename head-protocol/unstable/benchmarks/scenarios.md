--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-14 15:23:04.973218543 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1159.72 | n/a | 25.3 | 25.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 222.22 | 230.01 | 4.4 | 5.0 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1055.37 | n/a | 27.7 | 28.2 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 170.34 | 176.91 | 5.8 | 9.5 |
| Nodes=1, Mixed, fire and forget | 30 | 0.4 | 82.88 | n/a | 361.3 | 361.8 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.2 | 124.37 | 191.85 | 8.0 | 6.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 970.41 | n/a | 60.2 | 61.6 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 145.93 | 145.57 | 13.5 | 18.5 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 762.55 | n/a | 76.7 | 78.5 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 111.99 | 108.99 | 17.7 | 26.0 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 922.04 | n/a | 63.7 | 64.3 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 115.08 | 109.56 | 17.2 | 24.0 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 784.61 | n/a | 111.3 | 112.9 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.7 | 123.60 | 122.18 | 23.9 | 32.5 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 661.03 | n/a | 133.4 | 135.0 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.9 | 97.03 | 96.04 | 30.2 | 40.2 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 760.16 | n/a | 116.3 | 118.2 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.9 | 104.26 | 100.55 | 28.4 | 36.4 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 25.3 |
| _P99_ | 25.8ms |
| _P95_ | 25.8ms |
| _P50_ | 25.5ms |
| _Tx validation time p50 (ms)_ | 9.3 |
| _End-to-end TPS_ | 1159.72 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 77.31 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.4 |
| _P99_ | 6.5ms |
| _P95_ | 5.0ms |
| _P50_ | 4.3ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 222.22 tx/s |
| _Sustained TPS_ | 230.01 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 222.22 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 27.7 |
| _P99_ | 28.3ms |
| _P95_ | 28.2ms |
| _P50_ | 27.9ms |
| _Tx validation time p50 (ms)_ | 13.3 |
| _End-to-end TPS_ | 1055.37 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 70.36 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.8 |
| _P99_ | 13.1ms |
| _P95_ | 9.5ms |
| _P50_ | 5.2ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 170.34 tx/s |
| _Sustained TPS_ | 176.91 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 170.34 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 361.3 |
| _P99_ | 361.8ms |
| _P95_ | 361.8ms |
| _P50_ | 361.6ms |
| _Tx validation time p50 (ms)_ | 9.1 |
| _End-to-end TPS_ | 82.88 tx/s |
| _Backlog drain time (s)_ | 0.4 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 5.53 /s |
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
| _Avg. Confirmation Time (ms)_ | 8.0 |
| _P99_ | 68.2ms |
| _P95_ | 6.8ms |
| _P50_ | 5.0ms |
| _Tx validation time p50 (ms)_ | 1.6 |
| _End-to-end TPS_ | 124.37 tx/s |
| _Sustained TPS_ | 191.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 124.37 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 60.2 |
| _P99_ | 61.7ms |
| _P95_ | 61.6ms |
| _P50_ | 60.5ms |
| _Tx validation time p50 (ms)_ | 20.3 |
| _End-to-end TPS_ | 970.41 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 32.35 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.5 |
| _P99_ | 24.7ms |
| _P95_ | 18.5ms |
| _P50_ | 12.9ms |
| _Tx validation time p50 (ms)_ | 3.2 |
| _End-to-end TPS_ | 145.93 tx/s |
| _Sustained TPS_ | 145.57 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 145.93 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 76.7 |
| _P99_ | 78.5ms |
| _P95_ | 78.5ms |
| _P50_ | 77.2ms |
| _Tx validation time p50 (ms)_ | 23.8 |
| _End-to-end TPS_ | 762.55 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.42 /s |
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
| _Avg. Confirmation Time (ms)_ | 17.7 |
| _P99_ | 31.7ms |
| _P95_ | 26.0ms |
| _P50_ | 16.6ms |
| _Tx validation time p50 (ms)_ | 4.6 |
| _End-to-end TPS_ | 111.99 tx/s |
| _Sustained TPS_ | 108.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 111.99 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 180.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 63.7 |
| _P99_ | 64.4ms |
| _P95_ | 64.3ms |
| _P50_ | 63.9ms |
| _Tx validation time p50 (ms)_ | 24.0 |
| _End-to-end TPS_ | 922.04 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 30.73 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 17.2 |
| _P99_ | 30.3ms |
| _P95_ | 24.0ms |
| _P50_ | 16.5ms |
| _Tx validation time p50 (ms)_ | 4.8 |
| _End-to-end TPS_ | 115.08 tx/s |
| _Sustained TPS_ | 109.56 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 115.08 /s |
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
| _Avg. Confirmation Time (ms)_ | 111.3 |
| _P99_ | 113.0ms |
| _P95_ | 112.9ms |
| _P50_ | 111.2ms |
| _Tx validation time p50 (ms)_ | 38.5 |
| _End-to-end TPS_ | 784.61 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 17.44 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.9 |
| _P99_ | 35.5ms |
| _P95_ | 32.5ms |
| _P50_ | 23.5ms |
| _Tx validation time p50 (ms)_ | 6.2 |
| _End-to-end TPS_ | 123.60 tx/s |
| _Sustained TPS_ | 122.18 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 83.77 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 173.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 133.4 |
| _P99_ | 135.2ms |
| _P95_ | 135.0ms |
| _P50_ | 133.4ms |
| _Tx validation time p50 (ms)_ | 50.2 |
| _End-to-end TPS_ | 661.03 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.69 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 30.2 |
| _P99_ | 45.7ms |
| _P95_ | 40.2ms |
| _P50_ | 30.1ms |
| _Tx validation time p50 (ms)_ | 8.7 |
| _End-to-end TPS_ | 97.03 tx/s |
| _Sustained TPS_ | 96.04 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 65.77 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 116.3 |
| _P99_ | 118.3ms |
| _P95_ | 118.2ms |
| _P50_ | 116.0ms |
| _Tx validation time p50 (ms)_ | 52.4 |
| _End-to-end TPS_ | 760.16 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 16.89 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 172.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.4 |
| _P99_ | 38.0ms |
| _P95_ | 36.4ms |
| _P50_ | 28.1ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 104.26 tx/s |
| _Sustained TPS_ | 100.55 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 70.66 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
