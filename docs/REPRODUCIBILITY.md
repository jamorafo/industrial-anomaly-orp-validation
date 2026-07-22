# Reproducibility workflow

## Local execution

```bash
Rscript -e 'install.packages("ggplot2")'
Rscript run_all.R
```

The workflow writes:

- replication-level CSV files to `outputs/data/`;
- summary CSV files to `outputs/data/`;
- publication tables in CSV and Markdown to `outputs/tables/`;
- publication figures in PDF and PNG to `outputs/figures/`;
- `outputs/config_snapshot.R`;
- `outputs/session_info.txt`.

## Validation

```bash
Rscript tests/run_tests.R
```

The checks verify the analytic threshold, mechanism truth ranges, binary data integrity, positive probability support, alert-positive and alert-negative verification, census recovery of finite-frame sensitivity, and expected output files.

## Clean rebuild

```bash
make clean
make all
```

Reference files ending in `_reference` document the independent verification run. R-generated files use the same base names without the `_reference` suffix.

## Manuscript synchronization

After `Rscript run_all.R`, copy the generated PDF/PNG figures and LaTeX table fragments into a dissertation checkout with:

```bash
Rscript scripts/sync_to_dissertation.R /path/to/dissertation
```

The synchronization is one-way: repository outputs overwrite the corresponding files under `chapters/anomaly_orp/figures` and `chapters/anomaly_orp/tables`.
