--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-04 16:01:23.318257729 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 231.6 |
| _P99_ | 233.5ms |
| _P95_ | 233.3ms |
| _P50_ | 232.0ms |
| _Tx validation time p50 (ms)_ | 82.2 |
| _End-to-end TPS_ | 1282.12 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.55 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 178.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1186.6 |
| _P99_ | 1204.7ms |
| _P95_ | 1203.5ms |
| _P50_ | 1186.4ms |
| _Tx validation time p50 (ms)_ | 440.5 |
| _End-to-end TPS_ | 746.76 tx/s |
| _Backlog drain time (s)_ | 1.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.66 /s |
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
| _Avg. Confirmation Time (ms)_ | 822.2 |
| _P99_ | 829.6ms |
| _P95_ | 829.1ms |
| _P50_ | 823.5ms |
| _Tx validation time p50 (ms)_ | 266.3 |
| _End-to-end TPS_ | 722.64 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.41 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 185.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
