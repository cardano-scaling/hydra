--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-03 09:50:25.827137936 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 348.3 |
| _P99_ | 350.7ms |
| _P95_ | 350.4ms |
| _P50_ | 348.6ms |
| _Tx validation time p50 (ms)_ | 220.5 |
| _End-to-end TPS_ | 854.72 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 5.70 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 178.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 813.2 |
| _P99_ | 839.0ms |
| _P95_ | 823.0ms |
| _P50_ | 811.9ms |
| _Tx validation time p50 (ms)_ | 346.4 |
| _End-to-end TPS_ | 1042.92 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 3.48 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 174.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 739.2 |
| _P99_ | 747.1ms |
| _P95_ | 746.4ms |
| _P50_ | 739.6ms |
| _Tx validation time p50 (ms)_ | 287.5 |
| _End-to-end TPS_ | 802.44 tx/s |
| _Backlog drain time (s)_ | 0.7 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.67 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 192.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
