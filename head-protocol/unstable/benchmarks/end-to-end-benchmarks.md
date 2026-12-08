--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-08 14:59:50.538948601 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 196.4 |
| _P99_ | 198.3ms |
| _P95_ | 198.1ms |
| _P50_ | 196.6ms |
| _Tx validation time p50 (ms)_ | 65.7 |
| _End-to-end TPS_ | 1511.25 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 10.08 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 179.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 809.0 |
| _P99_ | 814.8ms |
| _P95_ | 814.2ms |
| _P50_ | 809.6ms |
| _Tx validation time p50 (ms)_ | 347.0 |
| _End-to-end TPS_ | 1095.17 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.43 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 186.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 783.1 |
| _P99_ | 788.7ms |
| _P95_ | 788.3ms |
| _P50_ | 784.3ms |
| _Tx validation time p50 (ms)_ | 278.4 |
| _End-to-end TPS_ | 760.19 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.53 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 186.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
