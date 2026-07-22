# Dissertation integration

The dissertation chapter imports all generated materials from a single pair of directories:

```text
chapters/anomaly_orp/figures/
chapters/anomaly_orp/tables/
```

Both Demonstration I and Demonstration II use these locations. The public figures contain no embedded titles; interpretation belongs in the LaTeX captions. Figure environments in the definitive chapter use `[h!]`.

After reproducing the repository, synchronize the generated files with:

```bash
Rscript scripts/sync_to_dissertation.R /path/to/dissertation
```

The script copies:

- all PDF and PNG files from `outputs/figures/`;
- all `table_anomaly_*.tex` files from `outputs/tables/`.

The chapter source itself remains in the dissertation project rather than this computational repository.
