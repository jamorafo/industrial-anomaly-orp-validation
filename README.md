# Industrial Anomaly ORP Validation

This repository contains the definitive R workflow for the dissertation chapter **Objective Reference Points and Predictive Representativity in Industrial Anomaly Detection**.

It demonstrates two complementary validation problems:

1. **Failure-mechanism shift**: a locked radial detector is highly sensitive to a large mean shift but performs poorly under correlation change and gradual drift. The analysis separates purpose-specific ORP evidence, target adequacy (TAC), and source-to-target preservation (ETC).
2. **Costly anomaly verification**: a complete phase-1 operational frame is combined with a phase-2 probability sample of verified units. The analysis compares naive and design-weighted sensitivity estimation, TAC/ETC decisions, and cost-constrained verification allocation.

The repository is intentionally about **validation design**, not model selection. The detector, thresholds, inferential objectives, margins, and random seeds are fixed before evaluation.

## Repository structure

```text
industrial-anomaly-orp-validation/
├── R/
│   ├── config.R
│   ├── utils.R
│   ├── mechanism_shift.R
│   ├── detector_robustness.R
│   ├── two_phase_verification.R
│   ├── make_figures.R
│   └── make_tables.R
├── docs/
├── outputs/
│   ├── data/
│   ├── figures/
│   └── tables/       # CSV, Markdown, and dissertation-ready LaTeX
├── scripts/sync_to_dissertation.R
├── tests/run_tests.R
├── run_all.R
├── Makefile
└── .github/workflows/reproduce.yml
```

All publication figures are generated without embedded titles. Explanatory text belongs in the manuscript captions.

## Requirements

- R 4.2 or later
- `ggplot2` 3.4 or later
- `e1071`
- `isotree`

Install the external packages:

```r
install.packages(c("ggplot2", "e1071", "isotree"))
```

## Reproduce the complete analysis

From the repository root:

```bash
Rscript run_all.R
```

or:

```bash
make setup
make all
```

Run the checks separately with:

```bash
Rscript tests/run_tests.R
```

The full workflow writes replication-level results, summaries, CSV and Markdown tables, dissertation-ready LaTeX table fragments, PDF and PNG figures, the exact configuration snapshot, and `sessionInfo()`.

To copy the generated figures and LaTeX tables into a dissertation checkout with the expected `chapters/anomaly_orp/` structure:

```bash
Rscript scripts/sync_to_dissertation.R /path/to/dissertation
```

or:

```bash
make sync DISSERTATION_ROOT=/path/to/dissertation
```

## Fixed-seed policy

Seeds are fixed arbitrary integers in `R/config.R`. They do **not** encode dates, timestamps, execution times, run identifiers, or output filenames. Runtime metadata may identify an artifact, but it never determines the random state.

## Interpretation boundaries

The simulations support purpose-specific conclusions only:

- the mechanism-shift analysis concerns the three explicitly generated abnormal conditions;
- the two-phase analysis concerns estimation over the generated phase-1 frame under the stated verification design;
- weighting does not repair missing phase-1 regimes, absent failure mechanisms, zero verification support, or invalid reference labels;
- observation-level sensitivity is not automatically event recall, alarm burden, or detection lead time.

## Reference outputs and R regeneration

The release contains reference summary artifacts produced during an independent Python verification of the formulas and study design. No Python source is included in this public repository. Running `Rscript run_all.R` creates the definitive R-generated artifacts. Because R and Python use different random-number streams, Monte Carlo summaries are expected to agree within simulation error rather than match replication by replication. See `docs/CROSS_IMPLEMENTATION_VERIFICATION.md`.

## License and citation

The code is released under the MIT License.

## Detector-family robustness appendix

The repository also includes a focused robustness analysis for Demonstration I.
The main radial chi-square score is compared with two additional locked novelty
detectors: a radial-kernel one-class SVM and an Isolation Forest. All detectors
are fitted only to a fixed source-normal development sample, their thresholds
are locked using a separate source-normal calibration sample at the same 5%
false-alarm target, and no anomaly ORP is used for tuning. The analysis is not an
algorithm benchmark; it evaluates whether the ORP--TAC--ETC interpretation is
specific to the detector family.

The workflow generates:

- `outputs/data/detector_robustness_*` numerical results;
- `outputs/figures/fig_anom_detector_robustness.pdf` and `.png`;
- `outputs/tables/table_anomaly_detector_robustness.tex`;
