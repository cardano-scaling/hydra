--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-23 09:14:15.902529398 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1379.89 | n/a | 21.2 | 21.5 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 229.51 | 230.06 | 4.3 | 5.9 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 980.66 | n/a | 29.8 | 30.4 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.1 | 204.64 | 204.31 | 4.8 | 5.6 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1324.59 | n/a | 22.2 | 22.5 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 223.61 | 227.94 | 4.4 | 6.0 |
| Nodes=2, Constant, fire and forget | 60 | 0.0 | 1281.99 | n/a | 45.8 | 46.2 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.4 | 168.95 | 166.85 | 11.6 | 15.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 952.77 | n/a | 61.6 | 62.8 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.4 | 133.88 | 134.48 | 14.7 | 19.9 |
| Nodes=2, Mixed, fire and forget | 60 | 0.1 | 1146.03 | n/a | 51.2 | 52.2 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 130.83 | 125.94 | 15.1 | 21.8 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 862.49 | n/a | 102.5 | 103.5 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.7 | 134.41 | 134.51 | 22.0 | 29.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 771.83 | n/a | 114.0 | 116.4 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.9 | 103.38 | 102.64 | 28.8 | 36.7 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 1133.98 | n/a | 77.4 | 79.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.8 | 119.58 | 115.30 | 24.9 | 34.0 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 21.2 |
| _P99_ | 21.6ms |
| _P95_ | 21.5ms |
| _P50_ | 21.4ms |
| _Tx validation time p50 (ms)_ | 8.3 |
| _End-to-end TPS_ | 1379.89 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 91.99 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 172.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Constant, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.3 |
| _P99_ | 14.0ms |
| _P95_ | 5.9ms |
| _P50_ | 3.7ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 229.51 tx/s |
| _Sustained TPS_ | 230.06 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 229.51 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 177.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 29.8 |
| _P99_ | 30.4ms |
| _P95_ | 30.4ms |
| _P50_ | 30.3ms |
| _Tx validation time p50 (ms)_ | 7.3 |
| _End-to-end TPS_ | 980.66 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 65.38 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.8 |
| _P99_ | 10.6ms |
| _P95_ | 5.6ms |
| _P50_ | 4.5ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 204.64 tx/s |
| _Sustained TPS_ | 204.31 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 204.64 /s |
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
| _Avg. Confirmation Time (ms)_ | 22.2 |
| _P99_ | 22.5ms |
| _P95_ | 22.5ms |
| _P50_ | 22.3ms |
| _Tx validation time p50 (ms)_ | 8.2 |
| _End-to-end TPS_ | 1324.59 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 88.31 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.4 |
| _P99_ | 6.1ms |
| _P95_ | 6.0ms |
| _P50_ | 4.3ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 223.61 tx/s |
| _Sustained TPS_ | 227.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 223.61 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 45.8 |
| _P99_ | 46.2ms |
| _P95_ | 46.2ms |
| _P50_ | 46.0ms |
| _Tx validation time p50 (ms)_ | 18.3 |
| _End-to-end TPS_ | 1281.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 42.73 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 172.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 11.6 |
| _P99_ | 17.3ms |
| _P95_ | 15.8ms |
| _P50_ | 11.1ms |
| _Tx validation time p50 (ms)_ | 3.3 |
| _End-to-end TPS_ | 168.95 tx/s |
| _Sustained TPS_ | 166.85 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 168.95 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 178.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Growing, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 61.6 |
| _P99_ | 62.8ms |
| _P95_ | 62.8ms |
| _P50_ | 61.9ms |
| _Tx validation time p50 (ms)_ | 17.9 |
| _End-to-end TPS_ | 952.77 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 31.76 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 14.7 |
| _P99_ | 21.7ms |
| _P95_ | 19.9ms |
| _P50_ | 14.7ms |
| _Tx validation time p50 (ms)_ | 5.0 |
| _End-to-end TPS_ | 133.88 tx/s |
| _Sustained TPS_ | 134.48 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 133.88 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 51.2 |
| _P99_ | 52.2ms |
| _P95_ | 52.2ms |
| _P50_ | 51.4ms |
| _Tx validation time p50 (ms)_ | 25.8 |
| _End-to-end TPS_ | 1146.03 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 38.20 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 15.1 |
| _P99_ | 27.3ms |
| _P95_ | 21.8ms |
| _P50_ | 14.6ms |
| _Tx validation time p50 (ms)_ | 3.9 |
| _End-to-end TPS_ | 130.83 tx/s |
| _Sustained TPS_ | 125.94 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 130.83 /s |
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
| _Avg. Confirmation Time (ms)_ | 102.5 |
| _P99_ | 103.5ms |
| _P95_ | 103.5ms |
| _P50_ | 103.1ms |
| _Tx validation time p50 (ms)_ | 42.6 |
| _End-to-end TPS_ | 862.49 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.17 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 22.0 |
| _P99_ | 32.1ms |
| _P95_ | 29.4ms |
| _P50_ | 21.5ms |
| _Tx validation time p50 (ms)_ | 5.9 |
| _End-to-end TPS_ | 134.41 tx/s |
| _Sustained TPS_ | 134.51 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 91.10 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 114.0 |
| _P99_ | 116.4ms |
| _P95_ | 116.4ms |
| _P50_ | 114.7ms |
| _Tx validation time p50 (ms)_ | 48.0 |
| _End-to-end TPS_ | 771.83 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 17.15 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 176.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 28.8 |
| _P99_ | 37.3ms |
| _P95_ | 36.7ms |
| _P50_ | 28.4ms |
| _Tx validation time p50 (ms)_ | 8.0 |
| _End-to-end TPS_ | 103.38 tx/s |
| _Sustained TPS_ | 102.64 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 68.92 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 178.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 77.4 |
| _P99_ | 79.2ms |
| _P95_ | 79.1ms |
| _P50_ | 77.9ms |
| _Tx validation time p50 (ms)_ | 38.6 |
| _End-to-end TPS_ | 1133.98 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 25.20 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.9 |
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
| _P99_ | 37.8ms |
| _P95_ | 34.0ms |
| _P50_ | 24.2ms |
| _Tx validation time p50 (ms)_ | 6.4 |
| _End-to-end TPS_ | 119.58 tx/s |
| _Sustained TPS_ | 115.30 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 79.72 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
