--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-29 17:12:51.999037352 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1364.23 | n/a | 21.5 | 21.8 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 243.69 | 246.13 | 4.0 | 5.9 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 1337.68 | n/a | 21.9 | 22.2 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.1 | 207.67 | 207.68 | 4.8 | 6.7 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1217.57 | n/a | 24.2 | 24.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 234.99 | 232.35 | 4.2 | 4.8 |
| Nodes=2, Constant, fire and forget | 60 | 0.1 | 1086.63 | n/a | 53.9 | 55.0 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.3 | 178.89 | 182.02 | 10.9 | 14.0 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 1105.63 | n/a | 53.0 | 54.1 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.5 | 132.93 | 131.11 | 14.6 | 21.2 |
| Nodes=2, Mixed, fire and forget | 60 | 0.0 | 1215.08 | n/a | 48.4 | 49.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 130.62 | 125.15 | 15.2 | 19.9 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 968.56 | n/a | 90.6 | 91.9 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.6 | 146.57 | 144.62 | 20.3 | 29.0 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 941.08 | n/a | 94.2 | 95.5 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 112.58 | 112.86 | 26.1 | 33.4 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 988.49 | n/a | 88.8 | 90.8 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.8 | 117.95 | 118.70 | 24.9 | 32.3 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 21.5 |
| _P99_ | 21.8ms |
| _P95_ | 21.8ms |
| _P50_ | 21.7ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 1364.23 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 90.95 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.0 |
| _P99_ | 6.2ms |
| _P95_ | 5.9ms |
| _P50_ | 3.7ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 243.69 tx/s |
| _Sustained TPS_ | 246.13 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 243.69 /s |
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
| _Avg. Confirmation Time (ms)_ | 21.9 |
| _P99_ | 22.2ms |
| _P95_ | 22.2ms |
| _P50_ | 22.1ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 1337.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 89.18 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.8 |
| _P99_ | 11.0ms |
| _P95_ | 6.7ms |
| _P50_ | 4.3ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 207.67 tx/s |
| _Sustained TPS_ | 207.68 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 207.67 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 179.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 24.2 |
| _P99_ | 24.5ms |
| _P95_ | 24.5ms |
| _P50_ | 24.4ms |
| _Tx validation time p50 (ms)_ | 12.8 |
| _End-to-end TPS_ | 1217.57 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 81.17 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 171.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.2 |
| _P99_ | 6.7ms |
| _P95_ | 4.8ms |
| _P50_ | 4.1ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 234.99 tx/s |
| _Sustained TPS_ | 232.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 234.99 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 53.9 |
| _P99_ | 55.1ms |
| _P95_ | 55.0ms |
| _P50_ | 54.1ms |
| _Tx validation time p50 (ms)_ | 21.1 |
| _End-to-end TPS_ | 1086.63 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 36.22 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 10.9 |
| _P99_ | 15.5ms |
| _P95_ | 14.0ms |
| _P50_ | 10.4ms |
| _Tx validation time p50 (ms)_ | 2.7 |
| _End-to-end TPS_ | 178.89 tx/s |
| _Sustained TPS_ | 182.02 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 178.89 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 53.0 |
| _P99_ | 54.1ms |
| _P95_ | 54.1ms |
| _P50_ | 53.2ms |
| _Tx validation time p50 (ms)_ | 16.5 |
| _End-to-end TPS_ | 1105.63 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 36.85 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.6 |
| _P99_ | 26.8ms |
| _P95_ | 21.2ms |
| _P50_ | 14.1ms |
| _Tx validation time p50 (ms)_ | 4.3 |
| _End-to-end TPS_ | 132.93 tx/s |
| _Sustained TPS_ | 131.11 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 132.93 /s |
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
| _Avg. Confirmation Time (ms)_ | 48.4 |
| _P99_ | 49.2ms |
| _P95_ | 49.2ms |
| _P50_ | 48.6ms |
| _Tx validation time p50 (ms)_ | 17.2 |
| _End-to-end TPS_ | 1215.08 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 40.50 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 174.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 15.2 |
| _P99_ | 27.2ms |
| _P95_ | 19.9ms |
| _P50_ | 14.2ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 130.62 tx/s |
| _Sustained TPS_ | 125.15 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 130.62 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 90.6 |
| _P99_ | 92.0ms |
| _P95_ | 91.9ms |
| _P50_ | 91.7ms |
| _Tx validation time p50 (ms)_ | 30.3 |
| _End-to-end TPS_ | 968.56 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.52 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 20.3 |
| _P99_ | 31.5ms |
| _P95_ | 29.0ms |
| _P50_ | 19.7ms |
| _Tx validation time p50 (ms)_ | 5.2 |
| _End-to-end TPS_ | 146.57 tx/s |
| _Sustained TPS_ | 144.62 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 97.71 /s |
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
| _Avg. Confirmation Time (ms)_ | 94.2 |
| _P99_ | 95.5ms |
| _P95_ | 95.5ms |
| _P50_ | 94.6ms |
| _Tx validation time p50 (ms)_ | 38.5 |
| _End-to-end TPS_ | 941.08 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 20.91 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 173.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 26.1 |
| _P99_ | 38.7ms |
| _P95_ | 33.4ms |
| _P50_ | 26.0ms |
| _Tx validation time p50 (ms)_ | 6.7 |
| _End-to-end TPS_ | 112.58 tx/s |
| _Sustained TPS_ | 112.86 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 77.56 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 88.8 |
| _P99_ | 90.9ms |
| _P95_ | 90.8ms |
| _P50_ | 89.3ms |
| _Tx validation time p50 (ms)_ | 29.5 |
| _End-to-end TPS_ | 988.49 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.97 /s |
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
| _Avg. Confirmation Time (ms)_ | 24.9 |
| _P99_ | 36.2ms |
| _P95_ | 32.3ms |
| _P50_ | 24.4ms |
| _Tx validation time p50 (ms)_ | 6.2 |
| _End-to-end TPS_ | 117.95 tx/s |
| _Sustained TPS_ | 118.70 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 62 |
| _Snapshots per second_ | 81.25 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 180.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
