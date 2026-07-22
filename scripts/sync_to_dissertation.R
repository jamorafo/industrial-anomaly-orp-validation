#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("Usage: Rscript scripts/sync_to_dissertation.R /path/to/dissertation")
}
root <- normalizePath(args[[1]], mustWork = TRUE)
figure_target <- file.path(root, "chapters", "anomaly_orp", "figures")
table_target <- file.path(root, "chapters", "anomaly_orp", "tables")
dir.create(figure_target, recursive = TRUE, showWarnings = FALSE)
dir.create(table_target, recursive = TRUE, showWarnings = FALSE)

figure_files <- list.files("outputs/figures", pattern = "\\.(pdf|png)$", full.names = TRUE)
table_files <- list.files("outputs/tables", pattern = "^table_anomaly_.*\\.tex$", full.names = TRUE)

if (!length(figure_files) || !length(table_files)) {
  stop("Generated outputs are missing. Run `Rscript run_all.R` first.")
}

if (!all(file.copy(figure_files, figure_target, overwrite = TRUE))) {
  stop("One or more figures could not be copied.")
}
if (!all(file.copy(table_files, table_target, overwrite = TRUE))) {
  stop("One or more LaTeX tables could not be copied.")
}
message("Synchronized ", length(figure_files), " figures and ", length(table_files),
        " tables to ", root)
