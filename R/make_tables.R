format_fixed <- function(x, digits = 3) {
  ifelse(is.na(x), "--", formatC(x, format = "f", digits = digits))
}

write_latex_mechanism_table <- function(mechanism_table, path) {
  order_ids <- c("internal_mean_shift", "correlation_shift", "gradual_drift")
  x <- mechanism_table[match(order_ids, mechanism_table$mechanism), ]
  tac <- ifelse(x$adequate_rate >= 0.999, "Adequate",
                ifelse(x$not_adequate_rate >= 0.999, "Not adequate", "Mixed"))
  etc <- ifelse(is.na(x$etc_not_transported_rate), "--",
                ifelse(x$etc_not_transported_rate >= 0.999, "Not transported", "Mixed"))
  gap <- ifelse(is.na(x$mean_gap), "--", format_fixed(x$mean_gap))
  range <- sprintf("$[%s,\\,%s]$", format_fixed(x$empirical_q025), format_fixed(x$empirical_q975))
  rows <- sprintf("%s & %d & %s & %s & %s & %s & %s \\\\",
                  x$mechanism_label, x$n_anomaly, format_fixed(x$mean_sensitivity),
                  range, gap, tac, etc)
  lines <- c(
    "\\begin{table}[h!]", "\\centering", "\\small",
    "\\caption{Mechanism-specific sensitivity and ORP decision results.}",
    "\\label{tab:anom-mechanism-results}",
    "\\setlength{\\tabcolsep}{5pt}",
    "\\resizebox{\\textwidth}{!}{%", "\\begin{tabular}{lrrrrll}",
    "\\toprule",
    "ORP condition & $n_1$ & Mean sens. & Empirical 95\\% range & Mean $\\Delta$ & TAC & ETC \\\\",
    "\\midrule", rows, "\\bottomrule", "\\end{tabular}%", "}", "\\end{table}"
  )
  writeLines(lines, path, useBytes = TRUE)
}

write_latex_phase2_table <- function(phase2_table, path) {
  order_ids <- c("srs", "alert_enriched", "score_stratified",
                 "score_regime_stratified", "operator_review")
  rows <- lapply(order_ids, function(design) {
    d <- phase2_table[phase2_table$design == design, ]
    naive <- d[d$estimator == "naive", ]
    weighted <- d[d$estimator == "design_weighted", ]
    label <- d$design_label[1]
    verified <- if (nrow(weighted)) weighted$mean_verified_anomalies else naive$mean_verified_anomalies
    weighted_bias <- if (nrow(weighted)) format_fixed(weighted$bias) else "--"
    weighted_rmse <- if (nrow(weighted)) format_fixed(weighted$rmse) else "--"
    coverage <- if (nrow(weighted)) format_fixed(weighted$coverage) else "--"
    sprintf("%s & %s & %s & %s & %s & %s \\\\", label,
            format_fixed(verified, 1), format_fixed(naive$bias),
            weighted_bias, weighted_rmse, coverage)
  })
  lines <- c(
    "\\begin{table}[h!]", "\\centering", "\\small",
    "\\caption{Target-sensitivity estimation under alternative phase-2 verification designs.}",
    "\\label{tab:anom-phase2-results}",
    "\\setlength{\\tabcolsep}{5pt}",
    "\\resizebox{\\textwidth}{!}{%", "\\begin{tabular}{lrrrrr}",
    "\\toprule",
    "Verification design & Verified anomalies & Naive bias & Weighted bias & Weighted RMSE & Coverage \\\\",
    "\\midrule", unlist(rows), "\\bottomrule", "\\end{tabular}%", "}", "\\end{table}"
  )
  writeLines(lines, path, useBytes = TRUE)
}

write_latex_engineering_table <- function(engineering_table, path) {
  order_ids <- c("self_weighting_cost_budget", "score_regime_cost_budget", "cost_adjusted_neyman")
  x <- engineering_table[match(order_ids, engineering_table$design), ]
  rows <- sprintf("%s & %s & %s & %s & %s & %s \\\\",
                  x$design_label, format_fixed(x$mean_sample_n, 1),
                  format_fixed(x$mean_verified_anomalies, 1), format_fixed(x$bias),
                  format_fixed(x$rmse), format_fixed(x$mean_effective_n, 1))
  lines <- c(
    "\\begin{table}[h!]", "\\centering", "\\small",
    "\\caption{Verification allocation under a common standardized resource budget of 900 units.}",
    "\\label{tab:anom-engineering-allocation}",
    "\\setlength{\\tabcolsep}{6pt}",
    "\\resizebox{\\textwidth}{!}{%", "\\begin{tabular}{lrrrrr}",
    "\\toprule",
    "Allocation & Mean $n_2$ & Verified anomalies & Bias & RMSE & Weight $n_{\\mathrm{eff}}$ \\\\",
    "\\midrule", rows, "\\bottomrule", "\\end{tabular}%", "}", "\\end{table}"
  )
  writeLines(lines, path, useBytes = TRUE)
}

make_release_tables <- function(mechanism_summary, phase2_summary, engineering_summary,
                                detector_robustness_summary = NULL,
                                output_dir = "outputs/tables") {
  ensure_dir(output_dir)

  gap_lookup <- mechanism_summary$gaps
  mechanism_table <- mechanism_summary$performance
  mechanism_table$mean_gap <- NA_real_
  mechanism_table$etc_not_transported_rate <- NA_real_
  for (i in seq_len(nrow(mechanism_table))) {
    target <- mechanism_table$mechanism[i]
    match_row <- gap_lookup[gap_lookup$target_mechanism == target, ]
    if (nrow(match_row) == 1L) {
      mechanism_table$mean_gap[i] <- match_row$mean_gap
      mechanism_table$etc_not_transported_rate[i] <- match_row$not_transported_rate
    }
  }
  mechanism_table <- mechanism_table[, c(
    "mechanism", "mechanism_label", "n_anomaly", "true_sensitivity",
    "mean_sensitivity", "empirical_q025", "empirical_q975", "coverage",
    "adequate_rate", "not_adequate_rate", "mean_gap",
    "etc_not_transported_rate"
  )]
  write.csv(mechanism_table,
            file.path(output_dir, "mechanism_orp_results.csv"), row.names = FALSE)
  write_markdown_table(mechanism_table,
                       file.path(output_dir, "mechanism_orp_results.md"))
  write_latex_mechanism_table(
    mechanism_table, file.path(output_dir, "table_anomaly_mechanism_results.tex")
  )

  phase2_table <- phase2_summary[, c(
    "design", "design_label", "estimator", "mean_truth", "mean_estimate",
    "bias", "rmse", "coverage", "mean_interval_width",
    "mean_verified_anomalies", "mean_effective_n"
  )]
  phase2_table <- phase2_table[order(phase2_table$design, phase2_table$estimator), ]
  write.csv(phase2_table,
            file.path(output_dir, "two_phase_verification_results.csv"), row.names = FALSE)
  write_markdown_table(phase2_table,
                       file.path(output_dir, "two_phase_verification_results.md"))
  write_latex_phase2_table(
    phase2_table, file.path(output_dir, "table_anomaly_phase2_results.tex")
  )

  engineering_table <- engineering_summary[, c(
    "design", "design_label", "resource_budget", "mean_sample_n",
    "mean_verification_cost", "mean_verified_anomalies", "bias", "rmse",
    "coverage", "mean_interval_width", "mean_effective_n"
  )]
  write.csv(engineering_table,
            file.path(output_dir, "engineering_allocation_results.csv"), row.names = FALSE)
  write_markdown_table(engineering_table,
                       file.path(output_dir, "engineering_allocation_results.md"))
  write_latex_engineering_table(
    engineering_table, file.path(output_dir, "table_anomaly_engineering_allocation.tex")
  )

  robustness_table <- NULL
  if (!is.null(detector_robustness_summary)) {
    robustness_table <- detector_robustness_summary$performance
    robustness_table$mean_gap <- NA_real_
    robustness_table$not_transported_rate <- NA_real_
    for (i in seq_len(nrow(robustness_table))) {
      target <- robustness_table$mechanism[i]
      detector <- robustness_table$detector[i]
      match_row <- detector_robustness_summary$gaps[
        detector_robustness_summary$gaps$detector == detector &
          detector_robustness_summary$gaps$target_mechanism == target,
      ]
      if (nrow(match_row) == 1L) {
        robustness_table$mean_gap[i] <- match_row$mean_gap
        robustness_table$not_transported_rate[i] <- match_row$not_transported_rate
      }
    }
    write.csv(
      robustness_table,
      file.path(output_dir, "detector_robustness_results.csv"),
      row.names = FALSE
    )
    write_markdown_table(
      robustness_table,
      file.path(output_dir, "detector_robustness_results.md")
    )
    write_latex_detector_robustness_table(
      robustness_table,
      file.path(output_dir, "table_anomaly_detector_robustness.tex")
    )

  }

  invisible(list(
    mechanism = mechanism_table,
    two_phase = phase2_table,
    engineering = engineering_table,
    detector_robustness = robustness_table
  ))
}

write_latex_detector_robustness_table <- function(robustness_table, path) {
  detector_order <- c("radial_chisq", "one_class_svm", "isolation_forest")
  mechanism_order <- c("internal_mean_shift", "correlation_shift", "gradual_drift")
  rows <- character()

  for (detector in detector_order) {
    for (mechanism in mechanism_order) {
      x <- robustness_table[
        robustness_table$detector == detector & robustness_table$mechanism == mechanism,
      ]
      if (nrow(x) != 1L) stop("Missing detector robustness summary row.")
      range <- sprintf(
        "$[%s,\\,%s]$",
        format_fixed(x$empirical_q025),
        format_fixed(x$empirical_q975)
      )
      adequate <- sprintf("%.1f\\%%", 100 * x$adequate_rate)
      gap <- ifelse(is.na(x$mean_gap), "--", format_fixed(x$mean_gap))
      not_transported <- ifelse(
        is.na(x$not_transported_rate),
        "--",
        sprintf("%.1f\\%%", 100 * x$not_transported_rate)
      )
      detector_label <- if (
        x$detector == "radial_chisq"
      ) "Radial $\\chi^2$ score" else x$detector_label
      rows <- c(rows, sprintf(
        "%s & %s & %s & %s & %s & %s & %s \\\\",
        detector_label,
        x$mechanism_label,
        format_fixed(x$mean_sensitivity),
        range,
        adequate,
        gap,
        not_transported
      ))
    }
    if (detector != tail(detector_order, 1)) rows <- c(rows, "\\addlinespace")
  }

  lines <- c(
    "\\begin{table}[h!]",
    "\\centering",
    "\\small",
    "\\caption{Detector-family robustness of the mechanism-shift demonstration. TAC is summarized by the proportion of replications classified as adequate; ETC is summarized by the proportion classified as not transported.}",
    "\\label{tab:anom-detector-robustness}",
    "\\setlength{\\tabcolsep}{4pt}",
    "\\resizebox{\\textwidth}{!}{%",
    "\\begin{tabular}{llrrrrr}",
    "\\toprule",
    "Detector & ORP condition & Mean sens. & Empirical 95\\% range & TAC adequate & Mean $\\Delta$ & ETC not transp. \\\\",
    "\\midrule",
    rows,
    "\\bottomrule",
    "\\end{tabular}%",
    "}",
    "\\vspace{2pt}",
    paste0(
      "\\parbox{\\textwidth}{",
      "\\footnotesize ",
      "\\textit{Note:} The empirical 95\\% range denotes the 2.5th and 97.5th ",
      "percentiles of the replication-specific point estimates. It describes ",
      "Monte Carlo variability and is not a confidence interval for a single ",
      "validation study.",
      "}"
    ),
    "\\end{table}"
  )
  writeLines(lines, path, useBytes = TRUE)
}
