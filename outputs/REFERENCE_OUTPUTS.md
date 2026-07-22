# Reference outputs

Files ending in `_reference` were generated during an independent Python implementation used to verify the formulas, estimands, and qualitative Monte Carlo conclusions while the dissertation chapter was revised.

They are included as transparent numerical benchmarks only. The publication workflow is entirely R-based:

```bash
Rscript run_all.R
```

That command creates the canonical files without the `_reference` suffix. R and Python use different random-number streams, so Monte Carlo summaries should agree within simulation error rather than match replication by replication. No Python source is included in the public repository.
