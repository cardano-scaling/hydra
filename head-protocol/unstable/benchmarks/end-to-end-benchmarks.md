--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-14 14:08:27.71779088 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 224.4 |
| _P99_ | 226.5ms |
| _P95_ | 226.4ms |
| _P50_ | 224.6ms |
| _Tx validation time p50 (ms)_ | 108.4 |
| _End-to-end TPS_ | 1323.09 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.82 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 578.0 |
| _P99_ | 582.1ms |
| _P95_ | 581.7ms |
| _P50_ | 579.4ms |
| _Tx validation time p50 (ms)_ | 246.4 |
| _End-to-end TPS_ | 1530.63 tx/s |
| _Backlog drain time (s)_ | 0.6 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 3.40 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 175.1 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 729.2 |
| _P99_ | 735.7ms |
| _P95_ | 734.9ms |
| _P50_ | 729.5ms |
| _Tx validation time p50 (ms)_ | 140.1 |
| _End-to-end TPS_ | 814.94 tx/s |
| _Backlog drain time (s)_ | 0.7 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.72 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 186.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
