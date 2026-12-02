--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-02 15:01:46.939254377 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 439.0 |
| _P99_ | 440.4ms |
| _P95_ | 440.3ms |
| _P50_ | 439.2ms |
| _Tx validation time p50 (ms)_ | 195.5 |
| _End-to-end TPS_ | 680.66 tx/s |
| _Backlog drain time (s)_ | 0.4 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 4.54 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 178.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 883.3 |
| _P99_ | 925.6ms |
| _P95_ | 925.2ms |
| _P50_ | 872.9ms |
| _Tx validation time p50 (ms)_ | 435.4 |
| _End-to-end TPS_ | 951.58 tx/s |
| _Backlog drain time (s)_ | 0.9 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 3.17 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 176.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 758.7 |
| _P99_ | 766.1ms |
| _P95_ | 765.4ms |
| _P50_ | 759.6ms |
| _Tx validation time p50 (ms)_ | 153.3 |
| _End-to-end TPS_ | 782.61 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.61 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 185.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
