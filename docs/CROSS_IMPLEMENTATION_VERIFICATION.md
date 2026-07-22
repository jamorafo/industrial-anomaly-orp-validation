# Cross-implementation verification

The dissertation revision was numerically checked with an independent Python implementation before the definitive R workflow was prepared. The repository intentionally publishes only the R analysis.

The reference CSV files and publication figures included in this release are retained so that the first R execution can be compared against the earlier verification. Exact row-level equality is not expected because R and Python use different random-number generators. Agreement should be judged using:

- analytic threshold and truth values;
- direction and magnitude of sensitivity gaps;
- Monte Carlo means within expected simulation error;
- qualitative TAC and ETC conclusions;
- reduction of naive verification bias after design weighting;
- relative efficiency patterns among verification designs.

After running `Rscript run_all.R`, the R-generated artifacts should become the authoritative repository outputs.
