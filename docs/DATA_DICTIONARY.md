# Output data dictionary

## Demonstration I

- `replication`: Monte Carlo replication number.
- `mechanism`: abnormal ORP mechanism.
- `sensitivity`: detected abnormal observations divided by abnormal ORP size.
- `sensitivity_lower`, `sensitivity_upper`: Wilson interval limits.
- `tac_decision`: adequate, not adequate, or inconclusive.
- `degradation_gap`: internal mean-shift sensitivity minus target-mechanism sensitivity.
- `gap_lower`, `gap_upper`: Newcombe interval limits.
- `etc_decision`: transported, not transported, or inconclusive.

## Demonstration II

- `population`: source or target finite frame.
- `design`: phase-2 verification design.
- `estimator`: naive or design-weighted.
- `true_sensitivity`: latent finite-frame sensitivity used only for simulation assessment.
- `estimate`: estimated sensitivity.
- `se`: estimated standard error.
- `lower`, `upper`: interval limits.
- `verified_anomalies`: anomaly-positive units in the phase-2 sample.
- `weight_cv`: coefficient of variation of verification weights.
- `effective_n`: Kish-type weight effective sample size.
