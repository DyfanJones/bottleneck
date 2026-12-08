# Examples results

Generated 2026-12-08, R version 4.6.0 (2026-04-24). Each example is a small package with a known bottleneck;
the workload is drafted by `bn_workload()` from the package's own examples, the port is the reference
implementation in `examples/<name>/reference/`.

| example | known bottleneck | scan says | rank | share | predicted ceiling | function speedup | end-to-end speedup | verify | run time |
|---|---|---|---|---|---|---|---|---|---|
| sieve | `sieve` | port | 1 | 12% | 1.13-1.14x | 47.9x | 1.24x | pass | 40s |
| editdist | `edit_distance` | port | 1 | 25% | 1.18-1.33x | 167.7x | 1.27x | pass | 39s |
| bilinear | `bilinear` | port | 2 | 24% | 1.07-1.31x | 128.8x | 1.31x | pass | 45s |
| rolling | `rolling_sd` | port | 1 | 74% | 1.02-3.77x | 21.8x | 3.20x | pass | 162s |

Checks: the scan recommends the known function (`port`); verification passes; measured end-to-end speedup
does not exceed the scan's upper ceiling by more than 10% (the share is a sampled estimate; run to run it moves about 3 points,
which at a 20-25% share is 0.05-0.1x on the ceiling).
