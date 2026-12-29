--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-29 17:02:41.581329547 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 140.6 |
| _P99_ | 141.9ms |
| _P95_ | 141.9ms |
| _P50_ | 140.9ms |
| _Tx validation time p50 (ms)_ | 48.7 |
| _End-to-end TPS_ | 2109.56 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 14.06 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 178.0 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 601.4 |
| _P99_ | 625.5ms |
| _P95_ | 625.3ms |
| _P50_ | 597.9ms |
| _Tx validation time p50 (ms)_ | 225.1 |
| _End-to-end TPS_ | 1398.77 tx/s |
| _Backlog drain time (s)_ | 0.6 |
| _Snapshots observed_ | 3 |
| _Snapshots per second_ | 4.66 /s |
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
| _Avg. Confirmation Time (ms)_ | 305.0 |
| _P99_ | 309.8ms |
| _P95_ | 309.4ms |
| _P50_ | 305.1ms |
| _Tx validation time p50 (ms)_ | 99.0 |
| _End-to-end TPS_ | 1934.27 tx/s |
| _Backlog drain time (s)_ | 0.3 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 6.45 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 188.8 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
