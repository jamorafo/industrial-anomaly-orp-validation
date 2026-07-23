# Fixed configuration for the definitive dissertation simulations.
# Seeds are arbitrary reproducibility constants. They do not encode dates,
# timestamps, run identifiers, or artifact names.

simulation_config <- function() {
  list(
    tests = list(
      population_seed = 991L,
      sampling_seed = 992L
    ),
    mechanism = list(
      seed = 7319L,
      figure_seed = 18427L,
      n_replications = 1000L,
      n_normal_orp = 1000L,
      n_anomaly_orp = 200L,
      size_grid = c(25L, 100L, 200L, 1000L),
      internal_mean = c(3, 3),
      correlation = 0.95,
      drift_max = 1.5,
      false_alarm_quantile = 0.95,
      tac_threshold = 0.80,
      etc_margin = 0.10,
      confidence_level = 0.95
    ),
    detector_robustness = list(
      training_seed = 4673L,
      calibration_seed = 12893L,
      evaluation_seed = 24169L,
      iforest_seed = 37633L,
      n_training_normal = 2000L,
      n_calibration_normal = 5000L,
      n_replications = 500L,
      n_normal_orp = 1000L,
      n_anomaly_orp = 200L,
      false_alarm_quantile = 0.95,
      tac_threshold = 0.80,
      etc_margin = 0.10,
      confidence_level = 0.95,
      ocsvm_nu = 0.05,
      ocsvm_gamma = 0.50,
      iforest_ntrees = 300L,
      iforest_sample_size = 256L
    ),
    two_phase = list(
      population_seed = 6143L,
      sampling_seed = 28711L,
      n_replications = 600L,
      n_units_source = 12000L,
      n_units_target = 12000L,
      n_machines_source = 120L,
      n_machines_target = 120L,
      verification_budget_source = 800L,
      verification_budget_target = 800L,
      confidence_level = 0.95,
      tac_threshold = 0.55,
      etc_margin = 0.10,
      alert_threshold_quantile = 0.95,
      score_band_width = 0.75,
      machine_anomaly_sd = 0.35,
      machine_score_sd = 0.15,
      source = list(
        regime_labels = c("routine", "high_load", "degraded"),
        regime_probabilities = c(0.80, 0.15, 0.05),
        anomaly_probabilities = c(0.008, 0.020, 0.050),
        normal_score_means = c(0.00, 0.25, 0.50),
        anomaly_score_means = c(2.70, 2.40, 2.00),
        normal_score_sd = 1.0,
        anomaly_score_sd = 1.2
      ),
      target = list(
        regime_labels = c("routine", "high_load", "degraded"),
        regime_probabilities = c(0.70, 0.20, 0.10),
        anomaly_probabilities = c(0.010, 0.030, 0.080),
        normal_score_means = c(0.00, 0.30, 0.60),
        anomaly_score_means = c(2.40, 2.00, 1.50),
        normal_score_sd = 1.0,
        anomaly_score_sd = 1.2
      ),
      allocation = list(
        alert_shares = c(0.40, 0.60),
        score_shares = c(0.18, 0.27, 0.27, 0.28),
        band_priority = c(0.8, 1.4, 1.6, 1.2),
        regime_priority = c(1.0, 1.3, 1.8),
        minimum_per_nonempty_stratum = 4L
      ),
      operator_review = list(
        intercept = -4.0,
        alert_log_odds = 3.0,
        symptom_log_odds = 2.2,
        degraded_log_odds = 0.8
      ),
      engineering = list(
        population_seed = 9187L,
        sampling_seed = 35261L,
        n_replications = 300L,
        resource_budget = 900,
        regime_cost = c(1.00, 1.35, 1.80),
        band_cost = c(0.90, 1.00, 1.10, 1.25),
        planning_sensitivity = 0.60,
        planning_anomaly_probability = matrix(
          c(
            0.001, 0.008, 0.050, 0.250,
            0.002, 0.015, 0.080, 0.300,
            0.005, 0.030, 0.120, 0.350
          ),
          nrow = 3,
          byrow = TRUE
        ),
        minimum_per_nonempty_stratum = 2L
      )
    )
  )
}
