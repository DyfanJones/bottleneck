# Examples results

Generated 2026-11-24, R version 4.6.0 (2026-04-24). Each example is a small package with a known bottleneck;
the workload is drafted by `bn_workload()` from the package's own examples, the port is the reference
implementation in `examples/<name>/reference/`.

| example | known bottleneck | scan says | rank | share | predicted ceiling | function speedup | end-to-end speedup | verify | run time |
|---|---|---|---|---|---|---|---|---|---|
| sieve | `sieve` | port | 1 | 12% | 1.13-1.13x | 49.4x | 1.13x | pass | 33s |
| editdist | `edit_distance` | port | 1 | 23% | 1.16-1.30x | 146.9x | 1.31x | pass | 29s |
| bilinear | `bilinear` | port | 1 | 23% | 1.08-1.30x | 139.4x | 1.25x | pass | 31s |
| rolling | `rolling_sd` | port | 1 | 74% | 1.04-3.75x | 20.2x | 3.25x | pass | 116s |

Checks: the scan recommends the known function (`port`); verification passes; measured end-to-end speedup
does not exceed the scan's upper ceiling by more than 10% (the share is a sampled estimate; run to run it moves about 3 points,
which at a 20-25% share is 0.05-0.1x on the ceiling).
