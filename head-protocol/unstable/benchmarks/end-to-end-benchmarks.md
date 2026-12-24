--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-24 13:38:53.922791413 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 190.4 |
| _P99_ | 193.0ms |
| _P95_ | 192.8ms |
| _P50_ | 191.4ms |
| _Tx validation time p50 (ms)_ | 89.7 |
| _End-to-end TPS_ | 1551.97 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 10.35 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 180.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 750.8 |
| _P99_ | 762.7ms |
| _P95_ | 762.1ms |
| _P50_ | 753.9ms |
| _Tx validation time p50 (ms)_ | 324.8 |
| _End-to-end TPS_ | 1162.44 tx/s |
| _Backlog drain time (s)_ | 0.7 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 3.87 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 174.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 337.0 |
| _P99_ | 342.3ms |
| _P95_ | 341.8ms |
| _P50_ | 337.5ms |
| _Tx validation time p50 (ms)_ | 152.4 |
| _End-to-end TPS_ | 1750.32 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 5.83 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 184.3 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
