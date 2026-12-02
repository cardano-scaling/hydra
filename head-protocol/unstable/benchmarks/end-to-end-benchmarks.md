--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-02 11:21:05.02107313 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 175.5 |
| _P99_ | 185.1ms |
| _P95_ | 185.0ms |
| _P50_ | 174.0ms |
| _Tx validation time p50 (ms)_ | 75.5 |
| _End-to-end TPS_ | 1554.44 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 15.54 /s |
| _Avg txs per snapshot_ | 100.0 |
| _Peak node RSS (MB)_ | 173.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 990.2 |
| _P99_ | 1005.1ms |
| _P95_ | 1004.5ms |
| _P50_ | 998.7ms |
| _Tx validation time p50 (ms)_ | 411.1 |
| _End-to-end TPS_ | 887.28 tx/s |
| _Backlog drain time (s)_ | 1.0 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.97 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 172.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 897.9 |
| _P99_ | 1010.4ms |
| _P95_ | 1010.2ms |
| _P50_ | 1005.8ms |
| _Tx validation time p50 (ms)_ | 210.6 |
| _End-to-end TPS_ | 588.95 tx/s |
| _Backlog drain time (s)_ | 1.0 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 2.94 /s |
| _Avg txs per snapshot_ | 200.0 |
| _Peak node RSS (MB)_ | 182.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
