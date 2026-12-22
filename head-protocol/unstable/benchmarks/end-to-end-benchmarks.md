--- 
sidebar_label: 'End-to-end benchmarks' 
sidebar_position: 4 
--- 

# End-to-end benchmark results 

This page is intended to collect the latest end-to-end benchmark  results produced by Hydra's continuous integration (CI) system from  the latest `master` code.

:::caution

Please note that these results are approximate  as they are currently produced from limited cloud VMs and not controlled hardware.  Rather than focusing on the absolute results,   the emphasis should be on relative results,  such as how the timings for a scenario evolve as the code changes.

:::

_Generated at_  2026-12-22 20:51:49.415021112 UTC


## Baseline Scenario



| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 300 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 105.1 |
| _P99_ | 106.8ms |
| _P95_ | 106.3ms |
| _P50_ | 105.3ms |
| _Tx validation time p50 (ms)_ | 52.7 |
| _End-to-end TPS_ | 2801.06 tx/s |
| _Backlog drain time (s)_ | 0.1 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 18.67 /s |
| _Avg txs per snapshot_ | 150.0 |
| _Peak node RSS (MB)_ | 177.2 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1 |
      

## Three local nodes



| Number of nodes |  3 | 
| -- | -- |
| _Number of txs_ | 900 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 570.2 |
| _P99_ | 581.3ms |
| _P95_ | 581.0ms |
| _P50_ | 570.0ms |
| _Tx validation time p50 (ms)_ | 257.2 |
| _End-to-end TPS_ | 1547.04 tx/s |
| _Backlog drain time (s)_ | 0.6 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 3.44 /s |
| _Avg txs per snapshot_ | 450.0 |
| _Peak node RSS (MB)_ | 175.7 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 3 |
      

## Plateau 1000 UTxO

Each client splits its funds into 1000 outputs (1-in 10-out), then holds that plateau with full-value self-transfers so every snapshot carries the large UTxO set.

| Number of nodes |  1 | 
| -- | -- |
| _Number of txs_ | 600 |
| _Load mode_ | open-loop |
| _Avg. Confirmation Time (ms)_ | 525.4 |
| _P99_ | 530.3ms |
| _P95_ | 529.7ms |
| _P50_ | 525.8ms |
| _Tx validation time p50 (ms)_ | 215.7 |
| _End-to-end TPS_ | 1130.64 tx/s |
| _Backlog drain time (s)_ | 0.5 |
| _Snapshots observed_ | 2 |
| _Snapshots per second_ | 3.77 /s |
| _Avg txs per snapshot_ | 300.0 |
| _Peak node RSS (MB)_ | 189.9 |
| _Number of Invalid txs_ | 0 |
| _Refused submissions_ | 0 |
| _Fanout outputs_        | 1000 |
      
