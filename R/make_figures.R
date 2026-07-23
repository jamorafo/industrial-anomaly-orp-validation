require_ggplot2 <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required. Run install.packages('ggplot2').")
  }
}

save_plot_pair <- function(plot, stem, width, height, dpi = 320) {
  ggplot2::ggsave(paste0(stem, ".pdf"), plot, width = width, height = height,
                  units = "in", device = grDevices::pdf)
  ggplot2::ggsave(paste0(stem, ".png"), plot, width = width, height = height,
                  units = "in", dpi = dpi)
}

make_release_figures <- function(config, mechanism_results, mechanism_summary,
                                 phase2_summary, engineering_summary,
                                 detector_robustness_summary = NULL,
                                 output_dir = "outputs/figures") {
  require_ggplot2()
  ensure_dir(output_dir)
  theme_pub <- ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_blank(),
      plot.subtitle = ggplot2::element_blank(),
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(face = "plain"),
      legend.box = "horizontal"
    )

  cfg <- config$mechanism
  set.seed(cfg$figure_seed)
  n <- 12000L
  normal <- matrix(rnorm(2 * n), ncol = 2)
  internal <- sample_mechanism(n, "internal_mean_shift", cfg)
  correlation <- sample_mechanism(n, "correlation_shift", cfg)
  drift <- sample_mechanism(n, "gradual_drift", cfg)
  score_data <- rbind(
    data.frame(score = anomaly_score(correlation), condition = "External A: correlation shift"),
    data.frame(score = anomaly_score(drift), condition = "External B: gradual drift"),
    data.frame(score = anomaly_score(internal), condition = "Internal: mean shift"),
    data.frame(score = anomaly_score(normal), condition = "Normal operation")
  )
  score_data$condition <- factor(score_data$condition, levels = c(
    "External A: correlation shift", "External B: gradual drift",
    "Internal: mean shift", "Normal operation"
  ))
  palette <- c(
    "External A: correlation shift" = "#C8732D",
    "External B: gradual drift" = "#7666A4",
    "Internal: mean shift" = "#2C5D79",
    "Normal operation" = "#777777"
  )
  p_score <- ggplot2::ggplot(score_data,
                             ggplot2::aes(x = score, colour = condition, fill = condition)) +
    ggplot2::geom_density(alpha = 0.12, linewidth = 0.9, adjust = 1.05) +
    ggplot2::geom_vline(xintercept = mechanism_results$truth$threshold,
                        linetype = "dashed", linewidth = 0.7) +
    ggplot2::coord_cartesian(xlim = c(0, 26)) +
    ggplot2::scale_colour_manual(values = palette) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::labs(x = expression(paste("Anomaly score  ", s[f](x) == x^T*x)),
                  y = "Density") + theme_pub
  save_plot_pair(p_score, file.path(output_dir, "fig_anom_score_distributions"), 8.8, 5.2)

  perf <- mechanism_summary$performance
  perf$mechanism_label <- factor(perf$mechanism_label,
    levels = rev(c("Large mean shift", "Correlation-regime shift", "Gradual-drift mixture")))
  p_tac <- ggplot2::ggplot(perf,
      ggplot2::aes(x = mean_sensitivity, y = mechanism_label)) +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = empirical_q025, xmax = empirical_q975),
      width = 0.16, linewidth = 0.65, orientation = "y"
    ) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::geom_vline(xintercept = cfg$tac_threshold, linetype = "dashed") +
    ggplot2::scale_x_continuous(limits = c(0, 1), labels = function(x) sprintf("%.1f", x)) +
    ggplot2::labs(x = "Observation-level anomaly sensitivity", y = NULL) + theme_pub
  save_plot_pair(p_tac, file.path(output_dir, "fig_anom_sensitivity_tac"), 7.2, 3.5)

  gaps <- mechanism_summary$gaps
  gaps$target_mechanism_label <- factor(gaps$target_mechanism_label,
    levels = rev(c("Correlation-regime shift", "Gradual-drift mixture")))
  p_gap <- ggplot2::ggplot(gaps,
      ggplot2::aes(x = mean_gap, y = target_mechanism_label)) +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = empirical_q025, xmax = empirical_q975),
      width = 0.14, linewidth = 0.65, orientation = "y"
    ) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::geom_vline(xintercept = cfg$etc_margin, linetype = "dashed") +
    ggplot2::scale_x_continuous(limits = c(0, 1)) +
    ggplot2::labs(x = "Sensitivity degradation from internal ORP", y = NULL) + theme_pub
  save_plot_pair(p_gap, file.path(output_dir, "fig_anom_etc_gap"), 7.2, 3.2)

  phase <- phase2_summary
  phase$estimator_label <- factor(
    ifelse(phase$estimator == "design_weighted", "Design-weighted", "Naive"),
    levels = c("Design-weighted", "Naive")
  )
  phase$design_label <- factor(phase$design_label, levels = rev(c(
    "Simple random verification", "Alert-enriched verification",
    "Score-stratified verification", "Score-by-regime verification",
    "Operator-selected review"
  )))
  phase_palette <- c(
    "Design-weighted" = "#2C5D79",
    "Naive" = "#C8732D"
  )
  p_bias <- ggplot2::ggplot(
      phase,
      ggplot2::aes(
        x = bias, y = design_label,
        shape = estimator_label, colour = estimator_label
      )
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
    ggplot2::geom_point(
      size = 2.7,
      position = ggplot2::position_dodge(width = 0.45)
    ) +
    ggplot2::scale_shape_manual(values = c("Design-weighted" = 16, "Naive" = 17)) +
    ggplot2::scale_colour_manual(values = phase_palette) +
    ggplot2::labs(
      x = "Bias in estimated target sensitivity",
      y = NULL, shape = NULL, colour = NULL
    ) +
    theme_pub
  save_plot_pair(p_bias, file.path(output_dir, "fig_phase2_sensitivity_bias"), 7.6, 4.2)

  eng <- engineering_summary
  eng$design_label <- factor(eng$design_label, levels = c(
    "Self-weighting", "Score-by-regime", "Cost-adjusted anticipated Neyman"
  ))
  engineering_palette <- c(
    "Self-weighting" = "#777777",
    "Score-by-regime" = "#2C5D79",
    "Cost-adjusted anticipated Neyman" = "#C8732D"
  )

  # Place labels explicitly so the edge labels remain fully visible.
  eng$label_x <- eng$mean_verified_anomalies
  eng$label_y <- eng$rmse + 0.0025
  eng$label_hjust <- 0.5
  is_self <- eng$design_label == "Self-weighting"
  is_cost <- eng$design_label == "Cost-adjusted anticipated Neyman"
  eng$label_x[is_self] <- eng$mean_verified_anomalies[is_self] + 1.1
  eng$label_y[is_self] <- eng$rmse[is_self] + 0.0015
  eng$label_hjust[is_self] <- 0
  eng$label_x[is_cost] <- eng$mean_verified_anomalies[is_cost] - 1.0
  eng$label_hjust[is_cost] <- 1

  p_cost <- ggplot2::ggplot(
      eng,
      ggplot2::aes(
        x = mean_verified_anomalies,
        y = rmse,
        colour = design_label
      )
    ) +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = label_x, y = label_y,
        label = design_label, hjust = label_hjust
      ),
      size = 3.2,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(values = engineering_palette) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0.04, 0.08))
    ) +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0.08, 0.18))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      x = "Mean verified anomalies under common resource budget",
      y = "RMSE of target-sensitivity estimator"
    ) +
    theme_pub +
    ggplot2::theme(
      legend.position = "none",
      plot.margin = ggplot2::margin(t = 10, r = 18, b = 6, l = 10)
    )
  save_plot_pair(p_cost, file.path(output_dir, "fig_phase2_cost_efficiency"), 7.2, 3.8)

  if (!is.null(detector_robustness_summary)) {
    robust <- detector_robustness_summary$performance
    robust$mechanism_label <- factor(
      robust$mechanism_label,
      levels = rev(c(
        "Large mean shift",
        "Correlation-regime shift",
        "Gradual-drift mixture"
      ))
    )
    robust$detector_label <- factor(
      robust$detector_label,
      levels = c(
        "Radial chi-square score",
        "One-class SVM",
        "Isolation Forest"
      )
    )
    robustness_palette <- c(
      "Radial chi-square score" = "#2C5D79",
      "One-class SVM" = "#C8732D",
      "Isolation Forest" = "#7666A4"
    )
    p_robust <- ggplot2::ggplot(
      robust,
      ggplot2::aes(
        x = mean_sensitivity,
        y = mechanism_label,
        colour = detector_label,
        shape = detector_label
      )
    ) +
      ggplot2::geom_errorbar(
        ggplot2::aes(xmin = empirical_q025, xmax = empirical_q975),
        width = 0.12,
        linewidth = 0.6,
        orientation = "y",
        position = ggplot2::position_dodge(width = 0.52)
      ) +
      ggplot2::geom_point(
        size = 2.5,
        position = ggplot2::position_dodge(width = 0.52)
      ) +
      ggplot2::geom_vline(
        xintercept = config$detector_robustness$tac_threshold,
        linetype = "dashed"
      ) +
      ggplot2::scale_colour_manual(values = robustness_palette) +
      ggplot2::scale_shape_manual(values = c(16, 17, 15)) +
      ggplot2::scale_x_continuous(
        limits = c(0, 1),
        labels = function(x) sprintf("%.1f", x)
      ) +
      ggplot2::labs(
        x = "Observation-level anomaly sensitivity",
        y = NULL,
        colour = NULL,
        shape = NULL
      ) +
      theme_pub
    save_plot_pair(
      p_robust,
      file.path(output_dir, "fig_anom_detector_robustness"),
      8.2,
      4.4
    )
  }

  invisible(TRUE)
}
