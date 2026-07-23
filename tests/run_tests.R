# Base-R numerical checks. This file is sourced by run_all.R and can also be
# executed directly with Rscript tests/run_tests.R.

if (!exists("simulation_config")) source("R/config.R")
if (!exists("wilson_interval")) source("R/utils.R")
if (!exists("mechanism_truth")) source("R/mechanism_shift.R")
if (!exists("run_detector_robustness")) source("R/detector_robustness.R")
if (!exists("generate_population")) source("R/two_phase_verification.R")

cfg <- simulation_config()
truth <- mechanism_truth(cfg$mechanism)

stopifnot(abs(truth$threshold - 5.991464547) < 1e-7)
stopifnot(abs(truth$false_positive_rate - 0.05) < 1e-10)
stopifnot(truth$sensitivity[["internal_mean_shift"]] > 0.95)
stopifnot(truth$sensitivity[["correlation_shift"]] < 0.12)
stopifnot(truth$sensitivity[["gradual_drift"]] > 0.15,
          truth$sensitivity[["gradual_drift"]] < 0.22)
stopifnot(cfg$detector_robustness$n_replications > 0L)
stopifnot(cfg$detector_robustness$ocsvm_nu > 0,
          cfg$detector_robustness$ocsvm_nu < 1)
stopifnot(cfg$detector_robustness$iforest_ntrees >= 100L)

set.seed(cfg$tests$population_seed)
frame <- generate_population("target", cfg$two_phase)
stopifnot(nrow(frame) == cfg$two_phase$n_units_target)
stopifnot(all(frame$alert %in% c(0L, 1L)))
stopifnot(all(frame$anomaly %in% c(0L, 1L)))

set.seed(cfg$tests$sampling_seed)
sample_data <- draw_probability_sample(
  frame, "score_regime_stratified", cfg$two_phase$verification_budget_target,
  cfg$two_phase
)
stopifnot(nrow(sample_data) == cfg$two_phase$verification_budget_target)
stopifnot(all(is.finite(sample_data$pi)), all(sample_data$pi > 0),
          all(sample_data$pi <= 1))
stopifnot(any(frame$alert[sample_data$index] == 0L),
          any(frame$alert[sample_data$index] == 1L))

# A census is a probability sample with pi = 1 and must reproduce the finite
# frame sensitivity exactly.
census <- data.frame(
  index = seq_len(nrow(frame)), pi = 1, stratum = 0L,
  N_h = nrow(frame), n_h = nrow(frame), design = "census"
)
census_est <- weighted_sensitivity(frame, census, cfg$two_phase$confidence_level)
stopifnot(abs(census_est$estimate - finite_population_sensitivity(frame)) < 1e-12)

# `run_all.R` enables the release-artifact checks after generating outputs.
# Direct execution of this file performs numerical checks only.
if (isTRUE(get0("check_release_outputs", ifnotfound = FALSE))) {
  required <- c(
    "outputs/data/mechanism_performance_summary.csv",
    "outputs/data/mechanism_gap_summary.csv",
    "outputs/data/detector_robustness_performance_summary.csv",
    "outputs/data/detector_robustness_gap_summary.csv",
    "outputs/data/two_phase_estimator_summary.csv",
    "outputs/data/engineering_allocation_summary.csv",
    "outputs/figures/fig_anom_score_distributions.pdf",
    "outputs/figures/fig_anom_sensitivity_tac.pdf",
    "outputs/figures/fig_anom_etc_gap.pdf",
    "outputs/figures/fig_anom_detector_robustness.pdf",
    "outputs/figures/fig_phase2_sensitivity_bias.pdf",
    "outputs/figures/fig_phase2_cost_efficiency.pdf",
    "outputs/tables/mechanism_orp_results.csv",
    "outputs/tables/detector_robustness_results.csv",
    "outputs/tables/two_phase_verification_results.csv",
    "outputs/tables/engineering_allocation_results.csv",
    "outputs/tables/table_anomaly_mechanism_results.tex",
    "outputs/tables/table_anomaly_detector_robustness.tex",
    "outputs/tables/table_anomaly_phase2_results.tex",
    "outputs/tables/table_anomaly_engineering_allocation.tex"
  )
  stopifnot(all(file.exists(required)))

  robustness_performance <- read.csv(
    "outputs/data/detector_robustness_performance_summary.csv",
    stringsAsFactors = FALSE
  )
  robustness_gaps <- read.csv(
    "outputs/data/detector_robustness_gap_summary.csv",
    stringsAsFactors = FALSE
  )
  stopifnot(length(unique(robustness_performance$detector)) == 3L)
  stopifnot(nrow(robustness_performance) == 9L)
  stopifnot(nrow(robustness_gaps) == 6L)
  stopifnot(all(robustness_performance$mean_sensitivity >= 0),
            all(robustness_performance$mean_sensitivity <= 1))
  stopifnot(all(robustness_performance$calibration_fpr >= 0.040),
            all(robustness_performance$calibration_fpr <= 0.060))
}

message("Numerical and repository checks passed.")
