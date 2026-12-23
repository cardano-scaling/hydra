--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-23 11:45:42.226685275 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 223.3 |
| _P99_ | 227.4ms |
| _P95_ | 227.0ms |
| _P50_ | 223.5ms |
| _Tx validation time p50 (ms)_ | 82.0 |
| _End-to-end TPS_ | 1316.64 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.78 /s |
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
| _Avg. Confirmation Time (ms)_ | 1114.9 |
| _P99_ | 1133.4ms |
| _P95_ | 1132.3ms |
| _P50_ | 1119.4ms |
| _Tx validation time p50 (ms)_ | 368.6 |
| _End-to-end TPS_ | 793.72 tx/s |
| _Backlog drain time (s)_ | 1.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.76 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 176.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1060.7 |
| _P99_ | 1074.8ms |
| _P95_ | 1074.3ms |
| _P50_ | 1058.7ms |
| _Tx validation time p50 (ms)_ | 212.6 |
| _End-to-end TPS_ | 557.89 tx/s |
| _Backlog drain time (s)_ | 1.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.86 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 185.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
