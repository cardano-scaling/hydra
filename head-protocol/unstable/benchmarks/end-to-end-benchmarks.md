--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-23 09:55:21.425442665 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 245.8 |
| _P99_ | 247.7ms |
| _P95_ | 247.4ms |
| _P50_ | 245.9ms |
| _Tx validation time p50 (ms)_ | 89.0 |
| _End-to-end TPS_ | 1205.62 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.04 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 179.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1070.8 |
| _P99_ | 1082.2ms |
| _P95_ | 1081.1ms |
| _P50_ | 1074.3ms |
| _Tx validation time p50 (ms)_ | 535.2 |
| _End-to-end TPS_ | 825.68 tx/s |
| _Backlog drain time (s)_ | 1.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.83 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 174.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 882.7 |
| _P99_ | 1005.2ms |
| _P95_ | 1005.0ms |
| _P50_ | 834.7ms |
| _Tx validation time p50 (ms)_ | 237.8 |
| _End-to-end TPS_ | 592.73 tx/s |
| _Backlog drain time (s)_ | 1.0 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 2.96 /s |
| _Avg txs per snapshot_ | 200.0 |
| _Peak node RSS (MB)_ | 187.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
