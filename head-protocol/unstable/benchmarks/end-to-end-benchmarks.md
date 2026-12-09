--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-09 08:32:56.915029816 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 205.0 |
| _P99_ | 208.5ms |
| _P95_ | 208.0ms |
| _P50_ | 205.2ms |
| _Tx validation time p50 (ms)_ | 105.7 |
| _End-to-end TPS_ | 1437.37 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 9.58 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 176.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 940.2 |
| _P99_ | 1015.8ms |
| _P95_ | 1015.3ms |
| _P50_ | 926.5ms |
| _Tx validation time p50 (ms)_ | 350.4 |
| _End-to-end TPS_ | 872.54 tx/s |
| _Backlog drain time (s)_ | 1.0 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 2.91 /s |
| _Avg txs per snapshot_ | 300.0 |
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
| _Avg. Confirmation Time (ms)_ | 806.6 |
| _P99_ | 824.4ms |
| _P95_ | 817.0ms |
| _P50_ | 807.6ms |
| _Tx validation time p50 (ms)_ | 265.5 |
| _End-to-end TPS_ | 709.30 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 3.55 /s |
| _Avg txs per snapshot_ | 200.0 |
| _Peak node RSS (MB)_ | 184.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
