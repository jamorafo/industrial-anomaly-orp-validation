mechanism_truth <- function(cfg) {
  threshold <- qchisq(cfg$false_alarm_quantile, df = 2)
  p_internal <- pchisq(threshold, df = 2, ncp = sum(cfg$internal_mean^2), lower.tail = FALSE)

  rho <- cfg$correlation
  eigenvalues <- c(1 + rho, 1 - rho)
  z_limit <- sqrt(threshold / eigenvalues[1])
  integrand <- function(z) {
    remainder <- threshold - eigenvalues[1] * z^2
    conditional <- ifelse(
      remainder <= 0,
      1,
      2 * pnorm(sqrt(remainder / eigenvalues[2]), lower.tail = FALSE)
    )
    dnorm(z) * conditional
  }
  inside <- integrate(integrand, lower = -z_limit, upper = z_limit,
                      rel.tol = 1e-11, subdivisions = 2000L)$value
  outside <- 2 * pnorm(z_limit, lower.tail = FALSE)
  p_correlation <- inside + outside

  drift_integrand <- function(u) {
    pchisq(threshold, df = 2, ncp = 2 * u^2, lower.tail = FALSE)
  }
  p_drift <- integrate(drift_integrand, lower = 0, upper = cfg$drift_max,
                       rel.tol = 1e-11)$value / cfg$drift_max

  list(
    threshold = threshold,
    false_positive_rate = pchisq(threshold, df = 2, lower.tail = FALSE),
    sensitivity = c(
      internal_mean_shift = p_internal,
      correlation_shift = p_correlation,
      gradual_drift = p_drift
    )
  )
}

sample_mechanism <- function(n, mechanism, cfg) {
  if (mechanism == "internal_mean_shift") {
    return(rmvnorm2(n, cfg$internal_mean, diag(2)))
  }
  if (mechanism == "correlation_shift") {
    covariance <- matrix(c(1, cfg$correlation, cfg$correlation, 1), 2, 2)
    return(rmvnorm2(n, c(0, 0), covariance))
  }
  if (mechanism == "gradual_drift") {
    u <- runif(n, 0, cfg$drift_max)
    return(matrix(rnorm(2 * n), ncol = 2) + cbind(u, u))
  }
  stop("Unknown mechanism: ", mechanism)
}

run_mechanism_primary <- function(cfg) {
  set.seed(cfg$seed)
  truth <- mechanism_truth(cfg)
  mechanisms <- names(truth$sensitivity)
  labels <- c(
    internal_mean_shift = "Large mean shift",
    correlation_shift = "Correlation-regime shift",
    gradual_drift = "Gradual-drift mixture"
  )

  performance <- vector("list", cfg$n_replications * length(mechanisms))
  gaps <- vector("list", cfg$n_replications * 2L)
  p_index <- 1L
  g_index <- 1L

  for (r in seq_len(cfg$n_replications)) {
    normal_x <- matrix(rnorm(2 * cfg$n_normal_orp), ncol = 2)
    false_alerts <- sum(anomaly_score(normal_x) > truth$threshold)
    fpr_ci <- wilson_interval(false_alerts, cfg$n_normal_orp, cfg$confidence_level)

    evaluated <- list()
    for (mechanism in mechanisms) {
      x <- sample_mechanism(cfg$n_anomaly_orp, mechanism, cfg)
      detections <- sum(anomaly_score(x) > truth$threshold)
      estimate <- detections / cfg$n_anomaly_orp
      ci <- wilson_interval(detections, cfg$n_anomaly_orp, cfg$confidence_level)
      row <- data.frame(
        replication = r,
        mechanism = mechanism,
        mechanism_label = unname(labels[mechanism]),
        n_anomaly = cfg$n_anomaly_orp,
        detections = detections,
        sensitivity = estimate,
        sensitivity_lower = ci[["lower"]],
        sensitivity_upper = ci[["upper"]],
        tac_decision = classify_tac(ci[["lower"]], ci[["upper"]], cfg$tac_threshold),
        false_alerts = false_alerts,
        n_normal = cfg$n_normal_orp,
        false_positive_rate = false_alerts / cfg$n_normal_orp,
        false_positive_lower = fpr_ci[["lower"]],
        false_positive_upper = fpr_ci[["upper"]],
        stringsAsFactors = FALSE
      )
      performance[[p_index]] <- row
      evaluated[[mechanism]] <- row
      p_index <- p_index + 1L
    }

    source <- evaluated[["internal_mean_shift"]]
    for (target in c("correlation_shift", "gradual_drift")) {
      target_row <- evaluated[[target]]
      ci <- newcombe_difference_interval(
        source$detections, source$n_anomaly,
        target_row$detections, target_row$n_anomaly,
        cfg$confidence_level
      )
      gaps[[g_index]] <- data.frame(
        replication = r,
        target_mechanism = target,
        target_mechanism_label = unname(labels[target]),
        degradation_gap = source$sensitivity - target_row$sensitivity,
        gap_lower = ci[["lower"]],
        gap_upper = ci[["upper"]],
        etc_decision = classify_etc(ci[["lower"]], ci[["upper"]], cfg$etc_margin),
        stringsAsFactors = FALSE
      )
      g_index <- g_index + 1L
    }
  }

  list(
    truth = truth,
    performance = do.call(rbind, performance),
    gaps = do.call(rbind, gaps)
  )
}

summarize_mechanism <- function(results, cfg) {
  perf <- results$performance
  gaps <- results$gaps
  truth <- results$truth
  mechanisms <- names(truth$sensitivity)

  perf_rows <- lapply(mechanisms, function(mechanism) {
    x <- perf[perf$mechanism == mechanism, ]
    target <- unname(truth$sensitivity[mechanism])
    data.frame(
      mechanism = mechanism,
      mechanism_label = x$mechanism_label[1],
      n_anomaly = x$n_anomaly[1],
      true_sensitivity = target,
      mean_sensitivity = mean(x$sensitivity),
      empirical_q025 = unname(quantile(x$sensitivity, 0.025)),
      empirical_q975 = unname(quantile(x$sensitivity, 0.975)),
      mean_ci_width = mean(x$sensitivity_upper - x$sensitivity_lower),
      coverage = mean(x$sensitivity_lower <= target & target <= x$sensitivity_upper),
      adequate_rate = mean(x$tac_decision == "adequate"),
      not_adequate_rate = mean(x$tac_decision == "not_adequate"),
      inconclusive_rate = mean(x$tac_decision == "inconclusive"),
      stringsAsFactors = FALSE
    )
  })

  gap_rows <- lapply(c("correlation_shift", "gradual_drift"), function(target) {
    x <- gaps[gaps$target_mechanism == target, ]
    true_gap <- unname(truth$sensitivity["internal_mean_shift"] - truth$sensitivity[target])
    data.frame(
      target_mechanism = target,
      target_mechanism_label = x$target_mechanism_label[1],
      true_gap = true_gap,
      mean_gap = mean(x$degradation_gap),
      empirical_q025 = unname(quantile(x$degradation_gap, 0.025)),
      empirical_q975 = unname(quantile(x$degradation_gap, 0.975)),
      mean_ci_width = mean(x$gap_upper - x$gap_lower),
      coverage = mean(x$gap_lower <= true_gap & true_gap <= x$gap_upper),
      transported_rate = mean(x$etc_decision == "transported"),
      not_transported_rate = mean(x$etc_decision == "not_transported"),
      inconclusive_rate = mean(x$etc_decision == "inconclusive"),
      stringsAsFactors = FALSE
    )
  })

  list(performance = do.call(rbind, perf_rows), gaps = do.call(rbind, gap_rows))
}

run_mechanism_size <- function(cfg) {
  set.seed(cfg$seed + 10000L)
  truth <- mechanism_truth(cfg)
  rows <- list()
  idx <- 1L
  for (n in cfg$size_grid) {
    for (r in seq_len(cfg$n_replications)) {
      for (mechanism in c("internal_mean_shift", "correlation_shift")) {
        x <- sample_mechanism(n, mechanism, cfg)
        detected <- sum(anomaly_score(x) > truth$threshold)
        ci <- wilson_interval(detected, n, cfg$confidence_level)
        rows[[idx]] <- data.frame(
          replication = r,
          n_anomaly = n,
          quantity = mechanism,
          estimate = detected / n,
          lower = ci[["lower"]],
          upper = ci[["upper"]],
          stringsAsFactors = FALSE
        )
        idx <- idx + 1L
      }
    }
  }
  do.call(rbind, rows)
}
