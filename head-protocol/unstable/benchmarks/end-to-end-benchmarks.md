--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-14 09:54:23.428119808 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 163.6 |
| _P99_ | 165.6ms |
| _P95_ | 165.5ms |
| _P50_ | 163.8ms |
| _Tx validation time p50 (ms)_ | 81.7 |
| _End-to-end TPS_ | 1808.14 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 12.05 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 179.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 633.9 |
| _P99_ | 646.1ms |
| _P95_ | 645.5ms |
| _P50_ | 636.8ms |
| _Tx validation time p50 (ms)_ | 246.8 |
| _End-to-end TPS_ | 1392.23 tx/s |
| _Backlog drain time (s)_ | 0.6 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 3.09 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 175.6 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 467.6 |
| _P99_ | 473.6ms |
| _P95_ | 473.0ms |
| _P50_ | 468.1ms |
| _Tx validation time p50 (ms)_ | 166.4 |
| _End-to-end TPS_ | 1265.81 tx/s |
| _Backlog drain time (s)_ | 0.5 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 4.22 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 189.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
