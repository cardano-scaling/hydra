--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-08 20:24:29.038425904 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 235.2 |
| _P99_ | 237.3ms |
| _P95_ | 237.1ms |
| _P50_ | 235.4ms |
| _Tx validation time p50 (ms)_ | 101.9 |
| _End-to-end TPS_ | 1262.31 tx/s |
| _Backlog drain time (s)_ | 0.2 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 8.42 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 179.4 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 1319.3 |
| _P99_ | 1328.1ms |
| _P95_ | 1327.2ms |
| _P50_ | 1316.8ms |
| _Tx validation time p50 (ms)_ | 682.0 |
| _End-to-end TPS_ | 674.54 tx/s |
| _Backlog drain time (s)_ | 1.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 1.50 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 175.5 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 804.0 |
| _P99_ | 811.5ms |
| _P95_ | 810.8ms |
| _P50_ | 803.0ms |
| _Tx validation time p50 (ms)_ | 348.9 |
| _End-to-end TPS_ | 738.80 tx/s |
| _Backlog drain time (s)_ | 0.8 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 2.46 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 188.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
