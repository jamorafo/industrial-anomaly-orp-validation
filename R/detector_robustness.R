require_detector_robustness_packages <- function() {
  required <- c("e1071", "isotree")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      "Detector robustness requires the following packages: ",
      paste(missing, collapse = ", "),
      ". Install them with install.packages(c(\"e1071\", \"isotree\"))."
    )
  }
  invisible(TRUE)
}

fit_standardizer <- function(x) {
  centre <- colMeans(x)
  scale <- apply(x, 2, stats::sd)
  if (any(!is.finite(scale)) || any(scale <= 0)) {
    stop("Training variables must have finite, positive standard deviations.")
  }
  list(centre = centre, scale = scale)
}

apply_standardizer <- function(x, standardizer) {
  z <- sweep(x, 2, standardizer$centre, FUN = "-")
  sweep(z, 2, standardizer$scale, FUN = "/")
}

ocsvm_anomaly_score <- function(model, x) {
  prediction <- stats::predict(model, x, decision.values = TRUE)
  decision <- attr(prediction, "decision.values")
  if (is.null(decision)) stop("One-class SVM prediction did not return decision values.")
  -as.numeric(decision)
}

fit_locked_robustness_detectors <- function(cfg, mechanism_cfg) {
  require_detector_robustness_packages()

  set.seed(cfg$training_seed)
  training_raw <- matrix(stats::rnorm(2 * cfg$n_training_normal), ncol = 2)
  standardizer <- fit_standardizer(training_raw)
  training_x <- apply_standardizer(training_raw, standardizer)

  ocsvm <- e1071::svm(
    x = training_x,
    y = NULL,
    type = "one-classification",
    kernel = "radial",
    gamma = cfg$ocsvm_gamma,
    nu = cfg$ocsvm_nu,
    scale = FALSE,
    cachesize = 200,
    tolerance = 0.001,
    shrinking = TRUE,
    fitted = FALSE
  )

  iforest <- isotree::isolation.forest(
    data = training_x,
    sample_size = min(cfg$iforest_sample_size, nrow(training_x)),
    ntrees = cfg$iforest_ntrees,
    ndim = 1,
    missing_action = "fail",
    standardize_data = FALSE,
    seed = cfg$iforest_seed,
    nthreads = 1L
  )

  set.seed(cfg$calibration_seed)
  calibration_raw <- matrix(stats::rnorm(2 * cfg$n_calibration_normal), ncol = 2)
  calibration_x <- apply_standardizer(calibration_raw, standardizer)

  radial_threshold <- stats::qchisq(mechanism_cfg$false_alarm_quantile, df = 2)
  ocsvm_calibration_score <- ocsvm_anomaly_score(ocsvm, calibration_x)
  iforest_calibration_score <- as.numeric(
    stats::predict(iforest, calibration_x, type = "score", nthreads = 1L)
  )

  thresholds <- c(
    radial_chisq = radial_threshold,
    one_class_svm = unname(stats::quantile(
      ocsvm_calibration_score,
      probs = cfg$false_alarm_quantile,
      type = 8,
      names = FALSE
    )),
    isolation_forest = unname(stats::quantile(
      iforest_calibration_score,
      probs = cfg$false_alarm_quantile,
      type = 8,
      names = FALSE
    ))
  )

  calibration_scores <- list(
    radial_chisq = anomaly_score(calibration_raw),
    one_class_svm = ocsvm_calibration_score,
    isolation_forest = iforest_calibration_score
  )
  calibration_fpr <- vapply(names(thresholds), function(detector) {
    mean(calibration_scores[[detector]] > thresholds[[detector]])
  }, numeric(1))

  list(
    standardizer = standardizer,
    models = list(one_class_svm = ocsvm, isolation_forest = iforest),
    thresholds = thresholds,
    calibration_fpr = calibration_fpr,
    labels = c(
      radial_chisq = "Radial chi-square score",
      one_class_svm = "One-class SVM",
      isolation_forest = "Isolation Forest"
    ),
    families = c(
      radial_chisq = "Parametric distance",
      one_class_svm = "Kernel boundary",
      isolation_forest = "Isolation based"
    )
  )
}

score_locked_robustness_detector <- function(detector, x, fitted) {
  if (detector == "radial_chisq") return(anomaly_score(x))

  standardized_x <- apply_standardizer(x, fitted$standardizer)
  if (detector == "one_class_svm") {
    return(ocsvm_anomaly_score(fitted$models$one_class_svm, standardized_x))
  }
  if (detector == "isolation_forest") {
    return(as.numeric(stats::predict(
      fitted$models$isolation_forest,
      standardized_x,
      type = "score",
      nthreads = 1L
    )))
  }
  stop("Unknown detector: ", detector)
}

run_detector_robustness <- function(cfg, mechanism_cfg) {
  fitted <- fit_locked_robustness_detectors(cfg, mechanism_cfg)
  detectors <- names(fitted$thresholds)
  mechanisms <- c("internal_mean_shift", "correlation_shift", "gradual_drift")
  mechanism_labels <- c(
    internal_mean_shift = "Large mean shift",
    correlation_shift = "Correlation-regime shift",
    gradual_drift = "Gradual-drift mixture"
  )

  performance <- vector(
    "list",
    cfg$n_replications * length(detectors) * length(mechanisms)
  )
  gaps <- vector("list", cfg$n_replications * length(detectors) * 2L)
  p_index <- 1L
  g_index <- 1L

  set.seed(cfg$evaluation_seed)
  for (r in seq_len(cfg$n_replications)) {
    normal_x <- matrix(stats::rnorm(2 * cfg$n_normal_orp), ncol = 2)
    mechanism_samples <- lapply(mechanisms, function(mechanism) {
      sample_mechanism(cfg$n_anomaly_orp, mechanism, mechanism_cfg)
    })
    names(mechanism_samples) <- mechanisms

    for (detector in detectors) {
      threshold <- fitted$thresholds[[detector]]
      normal_score <- score_locked_robustness_detector(detector, normal_x, fitted)
      false_alerts <- sum(normal_score > threshold)
      fpr_ci <- wilson_interval(false_alerts, cfg$n_normal_orp, cfg$confidence_level)
      evaluated <- list()

      for (mechanism in mechanisms) {
        score <- score_locked_robustness_detector(
          detector,
          mechanism_samples[[mechanism]],
          fitted
        )
        detections <- sum(score > threshold)
        estimate <- detections / cfg$n_anomaly_orp
        ci <- wilson_interval(detections, cfg$n_anomaly_orp, cfg$confidence_level)

        row <- data.frame(
          replication = r,
          detector = detector,
          detector_label = unname(fitted$labels[[detector]]),
          detector_family = unname(fitted$families[[detector]]),
          mechanism = mechanism,
          mechanism_label = unname(mechanism_labels[[mechanism]]),
          n_anomaly = cfg$n_anomaly_orp,
          detections = detections,
          sensitivity = estimate,
          sensitivity_lower = ci[["lower"]],
          sensitivity_upper = ci[["upper"]],
          tac_decision = classify_tac(ci[["lower"]], ci[["upper"]], cfg$tac_threshold),
          threshold = threshold,
          calibration_fpr = fitted$calibration_fpr[[detector]],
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
          source$detections,
          source$n_anomaly,
          target_row$detections,
          target_row$n_anomaly,
          cfg$confidence_level
        )
        gaps[[g_index]] <- data.frame(
          replication = r,
          detector = detector,
          detector_label = unname(fitted$labels[[detector]]),
          detector_family = unname(fitted$families[[detector]]),
          target_mechanism = target,
          target_mechanism_label = unname(mechanism_labels[[target]]),
          degradation_gap = source$sensitivity - target_row$sensitivity,
          gap_lower = ci[["lower"]],
          gap_upper = ci[["upper"]],
          etc_decision = classify_etc(ci[["lower"]], ci[["upper"]], cfg$etc_margin),
          stringsAsFactors = FALSE
        )
        g_index <- g_index + 1L
      }
    }
  }

  list(
    detector_specification = data.frame(
      detector = detectors,
      detector_label = unname(fitted$labels[detectors]),
      detector_family = unname(fitted$families[detectors]),
      threshold = unname(fitted$thresholds[detectors]),
      calibration_fpr = unname(fitted$calibration_fpr[detectors]),
      stringsAsFactors = FALSE
    ),
    performance = do.call(rbind, performance),
    gaps = do.call(rbind, gaps)
  )
}

summarize_detector_robustness <- function(results) {
  detector_ids <- unique(results$performance$detector)
  mechanism_ids <- c("internal_mean_shift", "correlation_shift", "gradual_drift")

  performance_rows <- list()
  p_index <- 1L
  for (detector in detector_ids) {
    for (mechanism in mechanism_ids) {
      x <- results$performance[
        results$performance$detector == detector &
          results$performance$mechanism == mechanism,
      ]
      performance_rows[[p_index]] <- data.frame(
        detector = detector,
        detector_label = x$detector_label[1],
        detector_family = x$detector_family[1],
        mechanism = mechanism,
        mechanism_label = x$mechanism_label[1],
        n_anomaly = x$n_anomaly[1],
        threshold = x$threshold[1],
        calibration_fpr = x$calibration_fpr[1],
        mean_false_positive_rate = mean(x$false_positive_rate),
        mean_sensitivity = mean(x$sensitivity),
        empirical_q025 = unname(stats::quantile(x$sensitivity, 0.025)),
        empirical_q975 = unname(stats::quantile(x$sensitivity, 0.975)),
        mean_ci_width = mean(x$sensitivity_upper - x$sensitivity_lower),
        adequate_rate = mean(x$tac_decision == "adequate"),
        not_adequate_rate = mean(x$tac_decision == "not_adequate"),
        inconclusive_rate = mean(x$tac_decision == "inconclusive"),
        stringsAsFactors = FALSE
      )
      p_index <- p_index + 1L
    }
  }

  gap_rows <- list()
  g_index <- 1L
  for (detector in detector_ids) {
    for (target in c("correlation_shift", "gradual_drift")) {
      x <- results$gaps[
        results$gaps$detector == detector &
          results$gaps$target_mechanism == target,
      ]
      gap_rows[[g_index]] <- data.frame(
        detector = detector,
        detector_label = x$detector_label[1],
        detector_family = x$detector_family[1],
        target_mechanism = target,
        target_mechanism_label = x$target_mechanism_label[1],
        mean_gap = mean(x$degradation_gap),
        empirical_q025 = unname(stats::quantile(x$degradation_gap, 0.025)),
        empirical_q975 = unname(stats::quantile(x$degradation_gap, 0.975)),
        mean_ci_width = mean(x$gap_upper - x$gap_lower),
        transported_rate = mean(x$etc_decision == "transported"),
        not_transported_rate = mean(x$etc_decision == "not_transported"),
        inconclusive_rate = mean(x$etc_decision == "inconclusive"),
        stringsAsFactors = FALSE
      )
      g_index <- g_index + 1L
    }
  }

  list(
    detector_specification = results$detector_specification,
    performance = do.call(rbind, performance_rows),
    gaps = do.call(rbind, gap_rows)
  )
}
