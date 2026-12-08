--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-08 15:58:21.01274889 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 218.5 |
| _P99_ | 222.1ms |
| _P95_ | 221.9ms |
| _P50_ | 219.9ms |
| _Tx validation time p50 (ms)_ | 84.2 |
| _End-to-end TPS_ | 1348.20 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.99 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 177.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1058.3 |
| _P99_ | 1098.7ms |
| _P95_ | 1097.8ms |
| _P50_ | 1054.8ms |
| _Tx validation time p50 (ms)_ | 363.2 |
| _End-to-end TPS_ | 818.74 tx/s |
| _Backlog drain time (s)_ | 1.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.82 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 176.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 777.4 |
| _P99_ | 788.9ms |
| _P95_ | 787.8ms |
| _P50_ | 776.3ms |
| _Tx validation time p50 (ms)_ | 221.9 |
| _End-to-end TPS_ | 759.97 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.53 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 186.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
