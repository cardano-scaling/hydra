--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-14 15:12:57.717442088 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 179.7 |
| _P99_ | 181.1ms |
| _P95_ | 180.9ms |
| _P50_ | 179.9ms |
| _Tx validation time p50 (ms)_ | 78.6 |
| _End-to-end TPS_ | 1653.68 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.02 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 176.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 747.9 |
| _P99_ | 759.7ms |
| _P95_ | 759.1ms |
| _P50_ | 749.8ms |
| _Tx validation time p50 (ms)_ | 309.4 |
| _End-to-end TPS_ | 1180.74 tx/s |
| _Backlog drain time (s)_ | 0.7 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.62 /s |
| _Avg txs per snapshot_ | 450.0 |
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
| _Avg. Confirmation Time (ms)_ | 705.7 |
| _P99_ | 713.2ms |
| _P95_ | 712.7ms |
| _P50_ | 706.7ms |
| _Tx validation time p50 (ms)_ | 273.7 |
| _End-to-end TPS_ | 840.74 tx/s |
| _Backlog drain time (s)_ | 0.7 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.80 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 184.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
