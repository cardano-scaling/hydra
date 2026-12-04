--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-04 16:07:31.633609522 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 216.3 |
| _P99_ | 219.5ms |
| _P95_ | 219.3ms |
| _P50_ | 217.7ms |
| _Tx validation time p50 (ms)_ | 90.2 |
| _End-to-end TPS_ | 1364.91 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 9.10 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 180.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 948.4 |
| _P99_ | 956.2ms |
| _P95_ | 954.4ms |
| _P50_ | 950.8ms |
| _Tx validation time p50 (ms)_ | 390.4 |
| _End-to-end TPS_ | 934.83 tx/s |
| _Backlog drain time (s)_ | 0.9 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.08 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 177.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 909.3 |
| _P99_ | 916.9ms |
| _P95_ | 916.1ms |
| _P50_ | 910.1ms |
| _Tx validation time p50 (ms)_ | 301.7 |
| _End-to-end TPS_ | 654.02 tx/s |
| _Backlog drain time (s)_ | 0.9 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.18 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 184.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
