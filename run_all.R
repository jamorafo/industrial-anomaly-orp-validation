#!/usr/bin/env Rscript

source("R/config.R")
source("R/utils.R")
source("R/mechanism_shift.R")
source("R/detector_robustness.R")
source("R/two_phase_verification.R")
source("R/make_tables.R")
source("R/make_figures.R")

config <- simulation_config()
ensure_dir("outputs/data")
ensure_dir("outputs/figures")
ensure_dir("outputs/tables")

message("Running Demonstration I: mechanism-specific ORPs...")
mechanism_results <- run_mechanism_primary(config$mechanism)
mechanism_summary <- summarize_mechanism(mechanism_results, config$mechanism)
size_results <- run_mechanism_size(config$mechanism)

write.csv(mechanism_results$performance,
          "outputs/data/mechanism_performance_replication_level.csv", row.names = FALSE)
write.csv(mechanism_results$gaps,
          "outputs/data/mechanism_gap_replication_level.csv", row.names = FALSE)
write.csv(mechanism_summary$performance,
          "outputs/data/mechanism_performance_summary.csv", row.names = FALSE)
write.csv(mechanism_summary$gaps,
          "outputs/data/mechanism_gap_summary.csv", row.names = FALSE)
write.csv(size_results,
          "outputs/data/mechanism_size_replication_level.csv", row.names = FALSE)


message("Running detector-family robustness appendix...")
detector_robustness_results <- run_detector_robustness(
  config$detector_robustness,
  config$mechanism
)
detector_robustness_summary <- summarize_detector_robustness(
  detector_robustness_results
)

write.csv(
  detector_robustness_results$detector_specification,
  "outputs/data/detector_robustness_specification.csv",
  row.names = FALSE
)
write.csv(
  detector_robustness_results$performance,
  "outputs/data/detector_robustness_performance_replication_level.csv",
  row.names = FALSE
)
write.csv(
  detector_robustness_results$gaps,
  "outputs/data/detector_robustness_gap_replication_level.csv",
  row.names = FALSE
)
write.csv(
  detector_robustness_summary$performance,
  "outputs/data/detector_robustness_performance_summary.csv",
  row.names = FALSE
)
write.csv(
  detector_robustness_summary$gaps,
  "outputs/data/detector_robustness_gap_summary.csv",
  row.names = FALSE
)

message("Running Demonstration II: two-phase verification ORPs...")
phase2_results <- run_two_phase_primary(config$two_phase)
phase2_summary <- summarize_two_phase(phase2_results)
engineering_results <- run_engineering_allocation(config$two_phase)
engineering_summary <- summarize_engineering_allocation(engineering_results)

write.csv(phase2_results$truth,
          "outputs/data/two_phase_truth_replication_level.csv", row.names = FALSE)
write.csv(phase2_results$estimates,
          "outputs/data/two_phase_estimates_replication_level.csv", row.names = FALSE)
write.csv(phase2_results$decisions,
          "outputs/data/two_phase_decisions_replication_level.csv", row.names = FALSE)
write.csv(phase2_summary,
          "outputs/data/two_phase_estimator_summary.csv", row.names = FALSE)
write.csv(engineering_results,
          "outputs/data/engineering_allocation_replication_level.csv", row.names = FALSE)
write.csv(engineering_summary,
          "outputs/data/engineering_allocation_summary.csv", row.names = FALSE)

make_release_tables(
  mechanism_summary,
  phase2_summary,
  engineering_summary,
  detector_robustness_summary
)
make_release_figures(
  config,
  mechanism_results,
  mechanism_summary,
  phase2_summary,
  engineering_summary,
  detector_robustness_summary
)

config_lines <- capture.output(dput(config))
writeLines(sub("[[:blank:]]+$", "", config_lines),
           "outputs/config_snapshot.R", useBytes = TRUE)
session_lines <- capture.output(sessionInfo())
writeLines(sub("[[:blank:]]+$", "", session_lines),
           "outputs/session_info.txt", useBytes = TRUE)

check_release_outputs <- TRUE
source("tests/run_tests.R")
message("All simulations, tables, figures, and validation checks completed.")
