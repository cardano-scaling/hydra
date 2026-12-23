--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-23 10:34:39.723476842 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 227.0 |
| _P99_ | 231.9ms |
| _P95_ | 231.6ms |
| _P50_ | 227.3ms |
| _Tx validation time p50 (ms)_ | 124.5 |
| _End-to-end TPS_ | 1291.50 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.61 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 178.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1020.4 |
| _P99_ | 1091.1ms |
| _P95_ | 1083.9ms |
| _P50_ | 1004.5ms |
| _Tx validation time p50 (ms)_ | 422.3 |
| _End-to-end TPS_ | 813.95 tx/s |
| _Backlog drain time (s)_ | 1.1 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 2.71 /s |
| _Avg txs per snapshot_ | 300.0 |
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
| _Avg. Confirmation Time (ms)_ | 837.4 |
| _P99_ | 890.1ms |
| _P95_ | 889.9ms |
| _P50_ | 834.2ms |
| _Tx validation time p50 (ms)_ | 271.0 |
| _End-to-end TPS_ | 658.12 tx/s |
| _Backlog drain time (s)_ | 0.9 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 3.29 /s |
| _Avg txs per snapshot_ | 200.0 |
| _Peak node RSS (MB)_ | 185.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
