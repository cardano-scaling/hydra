--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-22 21:29:12.723399952 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 184.1 |
| _P99_ | 186.9ms |
| _P95_ | 186.6ms |
| _P50_ | 184.3ms |
| _Tx validation time p50 (ms)_ | 68.9 |
| _End-to-end TPS_ | 1602.47 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 10.68 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 177.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1204.8 |
| _P99_ | 1218.8ms |
| _P95_ | 1218.4ms |
| _P50_ | 1209.6ms |
| _Tx validation time p50 (ms)_ | 500.7 |
| _End-to-end TPS_ | 738.15 tx/s |
| _Backlog drain time (s)_ | 1.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.64 /s |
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
| _Avg. Confirmation Time (ms)_ | 1013.1 |
| _P99_ | 1054.9ms |
| _P95_ | 1054.2ms |
| _P50_ | 1047.9ms |
| _Tx validation time p50 (ms)_ | 379.4 |
| _End-to-end TPS_ | 568.49 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.89 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 192.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
