--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-22 18:27:26.016805314 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 214.1 |
| _P99_ | 218.9ms |
| _P95_ | 218.5ms |
| _P50_ | 214.9ms |
| _Tx validation time p50 (ms)_ | 77.2 |
| _End-to-end TPS_ | 1368.29 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 9.12 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 176.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 984.7 |
| _P99_ | 1060.4ms |
| _P95_ | 1059.6ms |
| _P50_ | 1030.9ms |
| _Tx validation time p50 (ms)_ | 404.6 |
| _End-to-end TPS_ | 843.80 tx/s |
| _Backlog drain time (s)_ | 1.0 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 2.81 /s |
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
| _Avg. Confirmation Time (ms)_ | 851.9 |
| _P99_ | 862.3ms |
| _P95_ | 861.2ms |
| _P50_ | 851.2ms |
| _Tx validation time p50 (ms)_ | 286.9 |
| _End-to-end TPS_ | 695.35 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.32 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 185.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
