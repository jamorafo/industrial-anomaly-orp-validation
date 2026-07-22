locked_alert_threshold <- function(cfg) {
  cfg$source$normal_score_means[1] +
    cfg$source$normal_score_sd * qnorm(cfg$alert_threshold_quantile)
}

score_band <- function(score, threshold, width) {
  band <- rep(0L, length(score))
  band[score >= threshold - width & score < threshold] <- 1L
  band[score >= threshold & score < threshold + width] <- 2L
  band[score >= threshold + width] <- 3L
  band
}

generate_population <- function(population, cfg) {
  spec <- cfg[[population]]
  n <- cfg[[paste0("n_units_", population)]]
  n_machines <- cfg[[paste0("n_machines_", population)]]
  threshold <- locked_alert_threshold(cfg)

  machine_id <- sample(rep(seq_len(n_machines), length.out = n), n, replace = FALSE)
  machine_anomaly_effect <- rnorm(n_machines, 0, cfg$machine_anomaly_sd)
  machine_score_effect <- rnorm(n_machines, 0, cfg$machine_score_sd)
  regime <- sample.int(3L, n, replace = TRUE, prob = spec$regime_probabilities)

  base_p <- spec$anomaly_probabilities[regime]
  anomaly_p <- plogis(qlogis(base_p) + machine_anomaly_effect[machine_id])
  anomaly <- rbinom(n, 1L, anomaly_p)

  means <- ifelse(
    anomaly == 1L,
    spec$anomaly_score_means[regime],
    spec$normal_score_means[regime]
  )
  sds <- ifelse(anomaly == 1L, spec$anomaly_score_sd, spec$normal_score_sd)
  score <- rnorm(n, means + machine_score_effect[machine_id], sds)
  alert <- as.integer(score > threshold)

  symptom_p <- plogis(-3.2 + 2.5 * anomaly + 0.5 * (regime == 3L))
  unrecorded_symptom <- rbinom(n, 1L, symptom_p)

  data.frame(
    unit_id = seq_len(n),
    machine_id = machine_id,
    regime = regime,
    regime_label = spec$regime_labels[regime],
    anomaly = anomaly,
    score = score,
    alert = alert,
    unrecorded_symptom = unrecorded_symptom,
    threshold = threshold,
    stringsAsFactors = FALSE
  )
}

finite_population_sensitivity <- function(frame) {
  total_y <- sum(frame$anomaly)
  if (total_y == 0) return(NA_real_)
  sum(frame$alert * frame$anomaly) / total_y
}

draw_stratified_srs <- function(frame, stratum, allocation, design) {
  sampled <- list()
  cursor <- 1L
  for (h in sort(unique(stratum))) {
    idx <- which(stratum == h)
    n_h <- allocation[h + 1L]
    if (n_h <= 0L) next
    chosen <- sample(idx, n_h, replace = FALSE)
    sampled[[cursor]] <- data.frame(
      index = chosen,
      pi = n_h / length(idx),
      stratum = h,
      N_h = length(idx),
      n_h = n_h,
      stringsAsFactors = FALSE
    )
    cursor <- cursor + 1L
  }
  result <- do.call(rbind, sampled)
  result <- result[sample.int(nrow(result)), , drop = FALSE]
  result$design <- design
  rownames(result) <- NULL
  result
}

score_regime_strata <- function(frame, cfg) {
  band <- score_band(frame$score, frame$threshold[1], cfg$score_band_width)
  list(stratum = (frame$regime - 1L) * 4L + band, band = band)
}

draw_probability_sample <- function(frame, design, budget, cfg) {
  n <- nrow(frame)
  minimum <- cfg$allocation$minimum_per_nonempty_stratum
  if (design == "srs") {
    stratum <- rep(0L, n)
    allocation <- budget
  } else if (design == "alert_enriched") {
    stratum <- frame$alert
    counts <- tabulate(stratum + 1L, nbins = 2L)
    allocation <- largest_remainder_allocation(
      counts, cfg$allocation$alert_shares, budget, minimum
    )
  } else if (design == "score_stratified") {
    stratum <- score_band(frame$score, frame$threshold[1], cfg$score_band_width)
    counts <- tabulate(stratum + 1L, nbins = 4L)
    allocation <- largest_remainder_allocation(
      counts, cfg$allocation$score_shares, budget, minimum
    )
  } else if (design == "score_regime_stratified") {
    sr <- score_regime_strata(frame, cfg)
    stratum <- sr$stratum
    counts <- tabulate(stratum + 1L, nbins = 12L)
    priority <- as.vector(t(outer(cfg$allocation$regime_priority,
                                  cfg$allocation$band_priority)))
    allocation <- largest_remainder_allocation(
      counts, sqrt(pmax(counts, 1)) * priority, budget, minimum
    )
  } else {
    stop("Unknown probability design: ", design)
  }
  draw_stratified_srs(frame, stratum, allocation, design)
}

draw_operator_review <- function(frame, budget, cfg) {
  spec <- cfg$operator_review
  log_odds <- spec$intercept +
    spec$alert_log_odds * frame$alert +
    spec$symptom_log_odds * frame$unrecorded_symptom +
    spec$degraded_log_odds * (frame$regime == 3L)
  priority <- pmax(plogis(log_odds), 1e-12)
  chosen <- sample.int(nrow(frame), budget, replace = FALSE, prob = priority)
  data.frame(
    index = chosen,
    pi = NA_real_,
    stratum = 0L,
    N_h = nrow(frame),
    n_h = budget,
    design = "operator_review",
    stringsAsFactors = FALSE
  )
}

weighted_sensitivity <- function(frame, sample_data, level = 0.95) {
  idx <- sample_data$index
  y <- frame$anomaly[idx]
  a <- frame$alert[idx]
  values <- cbind(y = y, ay = a * y)
  weights <- 1 / sample_data$pi
  totals <- colSums(values * weights)

  covariance <- matrix(0, 2, 2)
  for (h in unique(sample_data$stratum)) {
    mask <- sample_data$stratum == h
    n_h <- sum(mask)
    N_h <- sample_data$N_h[which(mask)[1]]
    if (n_h <= 1L) next
    s_cov <- cov(values[mask, , drop = FALSE])
    covariance <- covariance + N_h^2 * (1 - n_h / N_h) * s_cov / n_h
  }

  total_y <- totals[["y"]]
  total_ay <- totals[["ay"]]
  if (!is.finite(total_y) || total_y <= 0) {
    return(list(estimate = NA_real_, se = NA_real_, lower = NA_real_, upper = NA_real_,
                verified_anomalies = sum(y), weight_cv = sd(weights) / mean(weights),
                effective_n = sum(weights)^2 / sum(weights^2)))
  }
  estimate <- total_ay / total_y
  gradient <- c(-total_ay / total_y^2, 1 / total_y)
  variance <- as.numeric(t(gradient) %*% covariance %*% gradient)
  se <- sqrt(max(variance, 0))
  z <- qnorm(0.5 + level / 2)
  list(
    estimate = estimate,
    se = se,
    lower = clip01(estimate - z * se),
    upper = clip01(estimate + z * se),
    verified_anomalies = sum(y),
    weight_cv = sd(weights) / mean(weights),
    effective_n = sum(weights)^2 / sum(weights^2)
  )
}

naive_sensitivity <- function(frame, sample_data, level = 0.95) {
  idx <- sample_data$index
  y <- frame$anomaly[idx]
  a <- frame$alert[idx]
  anomaly_n <- sum(y)
  detected <- sum(a * y)
  if (anomaly_n == 0) {
    return(list(estimate = NA_real_, se = NA_real_, lower = NA_real_, upper = NA_real_,
                verified_anomalies = 0L, effective_n = length(idx)))
  }
  estimate <- detected / anomaly_n
  ci <- wilson_interval(detected, anomaly_n, level)
  list(
    estimate = estimate,
    se = sqrt(estimate * (1 - estimate) / anomaly_n),
    lower = ci[["lower"]],
    upper = ci[["upper"]],
    verified_anomalies = anomaly_n,
    effective_n = length(idx)
  )
}

difference_estimate <- function(source, target, level = 0.95) {
  if (!is.finite(source$estimate) || !is.finite(target$estimate)) {
    return(list(estimate = NA_real_, se = NA_real_, lower = NA_real_, upper = NA_real_))
  }
  estimate <- source$estimate - target$estimate
  se <- sqrt(source$se^2 + target$se^2)
  z <- qnorm(0.5 + level / 2)
  list(estimate = estimate, se = se,
       lower = max(-1, estimate - z * se),
       upper = min(1, estimate + z * se))
}

run_two_phase_primary <- function(cfg) {
  set.seed(cfg$population_seed)
  population_states <- sample.int(.Machine$integer.max, cfg$n_replications, replace = FALSE)
  set.seed(cfg$sampling_seed)
  sampling_states <- sample.int(.Machine$integer.max, cfg$n_replications, replace = FALSE)

  designs <- c("srs", "alert_enriched", "score_stratified", "score_regime_stratified")
  estimate_rows <- list()
  decision_rows <- list()
  truth_rows <- list()
  e <- 1L
  d <- 1L

  for (r in seq_len(cfg$n_replications)) {
    set.seed(population_states[r])
    source_frame <- generate_population("source", cfg)
    target_frame <- generate_population("target", cfg)
    true_source <- finite_population_sensitivity(source_frame)
    true_target <- finite_population_sensitivity(target_frame)
    true_gap <- true_source - true_target
    truth_rows[[r]] <- data.frame(
      replication = r,
      source_sensitivity = true_source,
      target_sensitivity = true_target,
      degradation_gap = true_gap
    )

    set.seed(sampling_states[r])
    weighted <- list()
    for (population in c("source", "target")) {
      frame <- if (population == "source") source_frame else target_frame
      budget <- if (population == "source") cfg$verification_budget_source else cfg$verification_budget_target
      for (design in designs) {
        sample_data <- draw_probability_sample(frame, design, budget, cfg)
        weighted_est <- weighted_sensitivity(frame, sample_data, cfg$confidence_level)
        naive_est <- naive_sensitivity(frame, sample_data, cfg$confidence_level)
        weighted[[paste(design, population, sep = "::")]] <- weighted_est

        for (estimator in c("design_weighted", "naive")) {
          current <- if (estimator == "design_weighted") weighted_est else naive_est
          estimate_rows[[e]] <- data.frame(
            replication = r,
            population = population,
            design = design,
            estimator = estimator,
            true_sensitivity = if (population == "source") true_source else true_target,
            estimate = current$estimate,
            se = current$se,
            lower = current$lower,
            upper = current$upper,
            verified_anomalies = current$verified_anomalies,
            weight_cv = if (estimator == "design_weighted") weighted_est$weight_cv else NA_real_,
            effective_n = if (estimator == "design_weighted") weighted_est$effective_n else budget,
            stringsAsFactors = FALSE
          )
          e <- e + 1L
        }
      }

      operator <- draw_operator_review(frame, budget, cfg)
      operator_est <- naive_sensitivity(frame, operator, cfg$confidence_level)
      estimate_rows[[e]] <- data.frame(
        replication = r,
        population = population,
        design = "operator_review",
        estimator = "naive",
        true_sensitivity = if (population == "source") true_source else true_target,
        estimate = operator_est$estimate,
        se = operator_est$se,
        lower = operator_est$lower,
        upper = operator_est$upper,
        verified_anomalies = operator_est$verified_anomalies,
        weight_cv = NA_real_,
        effective_n = budget,
        stringsAsFactors = FALSE
      )
      e <- e + 1L
    }

    for (design in designs) {
      source_est <- weighted[[paste(design, "source", sep = "::")]]
      target_est <- weighted[[paste(design, "target", sep = "::")]]
      gap_est <- difference_estimate(source_est, target_est, cfg$confidence_level)
      decision_rows[[d]] <- data.frame(
        replication = r,
        design = design,
        true_target_sensitivity = true_target,
        true_gap = true_gap,
        tac_decision = classify_tac(target_est$lower, target_est$upper, cfg$tac_threshold),
        etc_decision = classify_etc(gap_est$lower, gap_est$upper, cfg$etc_margin),
        stringsAsFactors = FALSE
      )
      d <- d + 1L
    }
  }

  list(
    truth = do.call(rbind, truth_rows),
    estimates = do.call(rbind, estimate_rows),
    decisions = do.call(rbind, decision_rows)
  )
}

summarize_two_phase <- function(results) {
  labels <- c(
    srs = "Simple random verification",
    alert_enriched = "Alert-enriched verification",
    score_stratified = "Score-stratified verification",
    score_regime_stratified = "Score-by-regime verification",
    operator_review = "Operator-selected review"
  )
  target <- results$estimates[results$estimates$population == "target", ]
  groups <- split(target, interaction(target$design, target$estimator, drop = TRUE))
  rows <- lapply(groups, function(x) {
    err <- x$estimate - x$true_sensitivity
    valid <- is.finite(err)
    data.frame(
      design = x$design[1],
      design_label = unname(labels[x$design[1]]),
      estimator = x$estimator[1],
      mean_estimate = mean(x$estimate[valid]),
      mean_truth = mean(x$true_sensitivity[valid]),
      bias = mean(err[valid]),
      rmse = sqrt(mean(err[valid]^2)),
      coverage = mean(x$lower[valid] <= x$true_sensitivity[valid] &
                        x$true_sensitivity[valid] <= x$upper[valid]),
      mean_interval_width = mean(x$upper[valid] - x$lower[valid]),
      mean_verified_anomalies = mean(x$verified_anomalies[valid]),
      mean_effective_n = mean(x$effective_n[valid]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

phase2_unit_cost <- function(frame, cfg) {
  sr <- score_regime_strata(frame, cfg)
  cfg$engineering$regime_cost[frame$regime] * cfg$engineering$band_cost[sr$band + 1L]
}

draw_resource_budget_sample <- function(frame, design, budget, cfg) {
  sr <- score_regime_strata(frame, cfg)
  stratum <- sr$stratum
  counts <- tabulate(stratum + 1L, nbins = 12L)
  costs <- as.vector(t(outer(cfg$engineering$regime_cost, cfg$engineering$band_cost)))

  if (design == "self_weighting_cost_budget") {
    weights <- counts
  } else if (design == "score_regime_cost_budget") {
    priority <- as.vector(t(outer(cfg$allocation$regime_priority,
                                  cfg$allocation$band_priority)))
    weights <- counts * priority
  } else if (design == "cost_adjusted_neyman") {
    q <- as.vector(t(cfg$engineering$planning_anomaly_probability))
    alert_by_band <- rep(c(0, 0, 1, 1), 3)
    influence <- abs(alert_by_band - cfg$engineering$planning_sensitivity)
    anticipated_sd <- influence * sqrt(pmax(q * (1 - q), 1e-12))
    weights <- counts * anticipated_sd / sqrt(costs)
  } else {
    stop("Unknown resource allocation design: ", design)
  }

  allocation <- resource_constrained_allocation(
    counts, weights, costs, budget, cfg$engineering$minimum_per_nonempty_stratum
  )
  draw_stratified_srs(frame, stratum, allocation, design)
}

run_engineering_allocation <- function(cfg) {
  spec <- cfg$engineering
  set.seed(spec$population_seed)
  population_states <- sample.int(.Machine$integer.max, spec$n_replications, replace = FALSE)
  set.seed(spec$sampling_seed)
  sampling_states <- sample.int(.Machine$integer.max, spec$n_replications, replace = FALSE)
  designs <- c("self_weighting_cost_budget", "score_regime_cost_budget", "cost_adjusted_neyman")
  rows <- list()
  k <- 1L

  for (r in seq_len(spec$n_replications)) {
    set.seed(population_states[r])
    frame <- generate_population("target", cfg)
    truth <- finite_population_sensitivity(frame)
    unit_cost <- phase2_unit_cost(frame, cfg)
    set.seed(sampling_states[r])
    for (design in designs) {
      sample_data <- draw_resource_budget_sample(frame, design, spec$resource_budget, cfg)
      estimate <- weighted_sensitivity(frame, sample_data, cfg$confidence_level)
      rows[[k]] <- data.frame(
        replication = r,
        design = design,
        resource_budget = spec$resource_budget,
        sample_n = nrow(sample_data),
        verification_cost = sum(unit_cost[sample_data$index]),
        true_sensitivity = truth,
        estimate = estimate$estimate,
        lower = estimate$lower,
        upper = estimate$upper,
        verified_anomalies = estimate$verified_anomalies,
        weight_cv = estimate$weight_cv,
        effective_n = estimate$effective_n,
        stringsAsFactors = FALSE
      )
      k <- k + 1L
    }
  }
  do.call(rbind, rows)
}

summarize_engineering_allocation <- function(results) {
  labels <- c(
    self_weighting_cost_budget = "Self-weighting",
    score_regime_cost_budget = "Score-by-regime",
    cost_adjusted_neyman = "Cost-adjusted anticipated Neyman"
  )
  rows <- lapply(split(results, results$design), function(x) {
    err <- x$estimate - x$true_sensitivity
    data.frame(
      design = x$design[1],
      design_label = unname(labels[x$design[1]]),
      resource_budget = x$resource_budget[1],
      mean_sample_n = mean(x$sample_n),
      mean_verification_cost = mean(x$verification_cost),
      mean_verified_anomalies = mean(x$verified_anomalies),
      bias = mean(err),
      rmse = sqrt(mean(err^2)),
      coverage = mean(x$lower <= x$true_sensitivity & x$true_sensitivity <= x$upper),
      mean_interval_width = mean(x$upper - x$lower),
      mean_effective_n = mean(x$effective_n),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}
