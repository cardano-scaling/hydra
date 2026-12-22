--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-22 17:29:52.019987178 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 171.7 |
| _P99_ | 174.0ms |
| _P95_ | 173.8ms |
| _P50_ | 171.8ms |
| _Tx validation time p50 (ms)_ | 70.4 |
| _End-to-end TPS_ | 1721.20 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 11.47 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 176.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1060.3 |
| _P99_ | 1127.6ms |
| _P95_ | 1127.1ms |
| _P50_ | 1032.7ms |
| _Tx validation time p50 (ms)_ | 392.5 |
| _End-to-end TPS_ | 784.55 tx/s |
| _Backlog drain time (s)_ | 1.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.74 /s |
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
| _Avg. Confirmation Time (ms)_ | 909.8 |
| _P99_ | 916.6ms |
| _P95_ | 915.9ms |
| _P50_ | 910.1ms |
| _Tx validation time p50 (ms)_ | 296.5 |
| _End-to-end TPS_ | 654.33 tx/s |
| _Backlog drain time (s)_ | 0.9 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.18 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 184.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
