--- 
sidebar_label: 'Scenario benchmarks' 
sidebar_position: 5 
--- 

# Scenario benchmark results 

This page collects results from the scenario matrix: every combination  of cluster size, UTxO shape, and incremental-ops mode is exercised by  CI from the latest `master` code and reported below.

:::caution

Numbers are approximate. They come from cloud VMs rather than  controlled hardware, so the useful signal is the relative change  between cells and between commits, not the absolute throughput.

:::

_Generated at_  2026-12-22 21:01:28.927009473 UTC


## Summary across cells

TPS columns are rates (transactions per second); _Wall clock (s)_ is the measured elapsed time from the first tx submission to the last confirmation. Times are rounded to one decimal.

| Scenario | Txs | Wall clock (s) | End-to-end TPS (tx/s) | Sustained TPS (tx/s) | Avg conf (ms) | P95 conf (ms) |
| -- | -- | -- | -- | -- | -- | -- |
| Nodes=1, Constant, fire and forget | 30 | 0.0 | 1281.77 | n/a | 22.7 | 23.2 |
| Nodes=1, Constant, wait for tx valid | 30 | 0.1 | 244.22 | 251.34 | 4.0 | 5.2 |
| Nodes=1, Growing, fire and forget | 30 | 0.0 | 955.76 | n/a | 30.6 | 31.3 |
| Nodes=1, Growing, wait for tx valid | 30 | 0.2 | 187.00 | 189.83 | 5.3 | 8.0 |
| Nodes=1, Mixed, fire and forget | 30 | 0.0 | 1412.77 | n/a | 20.6 | 21.0 |
| Nodes=1, Mixed, wait for tx valid | 30 | 0.1 | 204.55 | 199.52 | 4.8 | 6.4 |
| Nodes=2, Constant, fire and forget | 60 | 0.0 | 1424.19 | n/a | 40.8 | 41.9 |
| Nodes=2, Constant, wait for tx valid | 60 | 0.3 | 181.23 | 180.95 | 10.9 | 14.8 |
| Nodes=2, Growing, fire and forget | 60 | 0.1 | 1193.32 | n/a | 48.8 | 49.5 |
| Nodes=2, Growing, wait for tx valid | 60 | 0.4 | 143.71 | 142.99 | 13.7 | 17.2 |
| Nodes=2, Mixed, fire and forget | 60 | 0.0 | 1232.35 | n/a | 47.6 | 48.1 |
| Nodes=2, Mixed, wait for tx valid | 60 | 0.5 | 123.89 | 116.59 | 16.0 | 34.5 |
| Nodes=3, Constant, fire and forget | 90 | 0.1 | 1063.36 | n/a | 83.0 | 83.6 |
| Nodes=3, Constant, wait for tx valid | 90 | 0.7 | 125.77 | 135.50 | 23.3 | 33.4 |
| Nodes=3, Growing, fire and forget | 90 | 0.1 | 971.95 | n/a | 90.4 | 92.4 |
| Nodes=3, Growing, wait for tx valid | 90 | 0.8 | 110.70 | 108.57 | 26.6 | 35.1 |
| Nodes=3, Mixed, fire and forget | 90 | 0.1 | 863.83 | n/a | 101.3 | 102.1 |
| Nodes=3, Mixed, wait for tx valid | 90 | 0.7 | 120.66 | 120.95 | 24.7 | 33.5 |


## Nodes=1, Constant, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 22.7 |
| _P99_ | 23.2ms |
| _P95_ | 23.2ms |
| _P50_ | 23.0ms |
| _Tx validation time p50 (ms)_ | 6.9 |
| _End-to-end TPS_ | 1281.77 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 85.45 /s |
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
| _Avg. Confirmation Time (ms)_ | 4.0 |
| _P99_ | 6.3ms |
| _P95_ | 5.2ms |
| _P50_ | 3.8ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 244.22 tx/s |
| _Sustained TPS_ | 251.34 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 244.22 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Growing, fire and forget



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 30.6 |
| _P99_ | 31.3ms |
| _P95_ | 31.3ms |
| _P50_ | 31.1ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 955.76 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 63.72 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Growing, wait for tx valid



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 5.3 |
| _P99_ | 14.6ms |
| _P95_ | 8.0ms |
| _P50_ | 4.7ms |
| _Tx validation time p50 (ms)_ | 1.4 |
| _End-to-end TPS_ | 187.00 tx/s |
| _Sustained TPS_ | 189.83 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 187.00 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 182.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 31 |
      

## Nodes=1, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 20.6 |
| _P99_ | 21.1ms |
| _P95_ | 21.0ms |
| _P50_ | 20.8ms |
| _Tx validation time p50 (ms)_ | 9.2 |
| _End-to-end TPS_ | 1412.77 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 94.18 /s |
| _Avg txs per snapshot_ | 15.0 |
| _Peak node RSS (MB)_ | 173.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=1, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 30 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 4.8 |
| _P99_ | 8.6ms |
| _P95_ | 6.4ms |
| _P50_ | 4.5ms |
| _Tx validation time p50 (ms)_ | 1.5 |
| _End-to-end TPS_ | 204.55 tx/s |
| _Sustained TPS_ | 199.52 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 30 |
| _Snapshots per second_ | 204.55 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 172.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Nodes=2, Constant, fire and forget



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 40.8 |
| _P99_ | 42.0ms |
| _P95_ | 41.9ms |
| _P50_ | 41.0ms |
| _Tx validation time p50 (ms)_ | 25.1 |
| _End-to-end TPS_ | 1424.19 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 47.47 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Constant, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 10.9 |
| _P99_ | 18.3ms |
| _P95_ | 14.8ms |
| _P50_ | 10.3ms |
| _Tx validation time p50 (ms)_ | 2.9 |
| _End-to-end TPS_ | 181.23 tx/s |
| _Sustained TPS_ | 180.95 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 181.23 /s |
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
| _Avg. Confirmation Time (ms)_ | 48.8 |
| _P99_ | 49.9ms |
| _P95_ | 49.5ms |
| _P50_ | 49.1ms |
| _Tx validation time p50 (ms)_ | 17.7 |
| _End-to-end TPS_ | 1193.32 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 39.78 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 62 |
      

## Nodes=2, Growing, wait for tx valid



| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 13.7 |
| _P99_ | 19.3ms |
| _P95_ | 17.2ms |
| _P50_ | 13.6ms |
| _Tx validation time p50 (ms)_ | 4.6 |
| _End-to-end TPS_ | 143.71 tx/s |
| _Sustained TPS_ | 142.99 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 143.71 /s |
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
| _Avg. Confirmation Time (ms)_ | 47.6 |
| _P99_ | 48.1ms |
| _P95_ | 48.1ms |
| _P50_ | 47.8ms |
| _Tx validation time p50 (ms)_ | 20.5 |
| _End-to-end TPS_ | 1232.35 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 41.08 /s |
| _Avg txs per snapshot_ | 30.0 |
| _Peak node RSS (MB)_ | 173.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=2, Mixed, wait for tx valid

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  2 | 
| -- | -- |
| _Number of txs_ | 60 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 16.0 |
| _P99_ | 41.8ms |
| _P95_ | 34.5ms |
| _P50_ | 14.1ms |
| _Tx validation time p50 (ms)_ | 4.5 |
| _End-to-end TPS_ | 123.89 tx/s |
| _Sustained TPS_ | 116.59 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 60 |
| _Snapshots per second_ | 123.89 /s |
| _Avg txs per snapshot_ | 1.0 |
| _Peak node RSS (MB)_ | 181.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 2 |
      

## Nodes=3, Constant, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 83.0 |
| _P99_ | 83.6ms |
| _P95_ | 83.6ms |
| _P50_ | 83.2ms |
| _Tx validation time p50 (ms)_ | 31.4 |
| _End-to-end TPS_ | 1063.36 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 23.63 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Constant, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 23.3 |
| _P99_ | 59.3ms |
| _P95_ | 33.4ms |
| _P50_ | 21.3ms |
| _Tx validation time p50 (ms)_ | 6.1 |
| _End-to-end TPS_ | 125.77 tx/s |
| _Sustained TPS_ | 135.50 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 85.25 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 176.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Nodes=3, Growing, fire and forget



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 90.4 |
| _P99_ | 92.4ms |
| _P95_ | 92.4ms |
| _P50_ | 90.2ms |
| _Tx validation time p50 (ms)_ | 32.8 |
| _End-to-end TPS_ | 971.95 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 21.60 /s |
| _Avg txs per snapshot_ | 45.0 |
| _Peak node RSS (MB)_ | 174.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Growing, wait for tx valid



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | closed-loop |
| _Avg. Confirmation Time (ms)_ | 26.6 |
| _P99_ | 37.3ms |
| _P95_ | 35.1ms |
| _P50_ | 26.7ms |
| _Tx validation time p50 (ms)_ | 7.6 |
| _End-to-end TPS_ | 110.70 tx/s |
| _Sustained TPS_ | 108.57 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 75.03 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 175.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 93 |
      

## Nodes=3, Mixed, fire and forget

Each client first grows its UTxO set (1-in to 2-out) for half of its tx budget, then contracts it back (2-in to 1-out) for the remainder.

| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 90 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 101.3 |
| _P99_ | 102.4ms |
| _P95_ | 102.1ms |
| _P50_ | 101.4ms |
| _Tx validation time p50 (ms)_ | 41.0 |
| _End-to-end TPS_ | 863.83 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 19.20 /s |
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
| _Avg. Confirmation Time (ms)_ | 24.7 |
| _P99_ | 35.6ms |
| _P95_ | 33.5ms |
| _P50_ | 24.0ms |
| _Tx validation time p50 (ms)_ | 6.8 |
| _End-to-end TPS_ | 120.66 tx/s |
| _Sustained TPS_ | 120.95 tx/s |
| _Backlog drain time (s)_ | 0.0 |
| _Snapshots observed_ | 61 |
| _Snapshots per second_ | 81.78 /s |
| _Avg txs per snapshot_ | 1.5 |
| _Peak node RSS (MB)_ | 174.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      
