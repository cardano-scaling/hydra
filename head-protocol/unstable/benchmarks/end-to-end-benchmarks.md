--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-24 14:04:38.12970988 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 231.4 |
| _P99_ | 234.0ms |
| _P95_ | 233.7ms |
| _P50_ | 232.0ms |
| _Tx validation time p50 (ms)_ | 89.1 |
| _End-to-end TPS_ | 1279.85 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.53 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 179.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1014.8 |
| _P99_ | 1039.3ms |
| _P95_ | 1038.6ms |
| _P50_ | 1014.8ms |
| _Tx validation time p50 (ms)_ | 454.1 |
| _End-to-end TPS_ | 865.48 tx/s |
| _Backlog drain time (s)_ | 1.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.92 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 175.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 507.2 |
| _P99_ | 518.5ms |
| _P95_ | 517.3ms |
| _P50_ | 505.9ms |
| _Tx validation time p50 (ms)_ | 166.5 |
| _End-to-end TPS_ | 1155.90 tx/s |
| _Backlog drain time (s)_ | 0.5 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 3.85 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 188.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
