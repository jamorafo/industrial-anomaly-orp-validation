ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}

clip01 <- function(x) pmin(1, pmax(0, x))

wilson_interval <- function(successes, trials, level = 0.95) {
  if (trials <= 0) return(c(lower = NA_real_, upper = NA_real_))
  z <- qnorm(0.5 + level / 2)
  p <- successes / trials
  denom <- 1 + z^2 / trials
  centre <- (p + z^2 / (2 * trials)) / denom
  half <- z * sqrt(p * (1 - p) / trials + z^2 / (4 * trials^2)) / denom
  c(lower = max(0, centre - half), upper = min(1, centre + half))
}

newcombe_difference_interval <- function(x1, n1, x2, n2, level = 0.95) {
  ci1 <- wilson_interval(x1, n1, level)
  ci2 <- wilson_interval(x2, n2, level)
  p1 <- x1 / n1
  p2 <- x2 / n2
  lower <- (p1 - p2) - sqrt((p1 - ci1[["lower"]])^2 + (ci2[["upper"]] - p2)^2)
  upper <- (p1 - p2) + sqrt((ci1[["upper"]] - p1)^2 + (p2 - ci2[["lower"]])^2)
  c(lower = max(-1, lower), upper = min(1, upper))
}

classify_tac <- function(lower, upper, threshold) {
  if (!is.finite(lower) || !is.finite(upper)) return("not_estimable")
  if (lower >= threshold) return("adequate")
  if (upper < threshold) return("not_adequate")
  "inconclusive"
}

classify_etc <- function(lower, upper, margin) {
  if (!is.finite(lower) || !is.finite(upper)) return("not_estimable")
  if (upper <= margin) return("transported")
  if (lower > margin) return("not_transported")
  "inconclusive"
}

rmvnorm2 <- function(n, mean = c(0, 0), covariance = diag(2)) {
  z <- matrix(rnorm(2 * n), ncol = 2)
  sweep(z %*% chol(covariance), 2, mean, FUN = "+")
}

anomaly_score <- function(x) rowSums(x^2)

largest_remainder_allocation <- function(counts, weights, total_sample, minimum = 2L) {
  counts <- as.integer(counts)
  weights <- as.numeric(weights)
  alloc <- integer(length(counts))
  nonempty <- counts > 0
  alloc[nonempty] <- pmin(counts[nonempty], minimum)
  if (sum(alloc) > total_sample) {
    alloc[] <- 0L
    for (h in order(weights, decreasing = TRUE)) {
      if (counts[h] > 0 && sum(alloc) < total_sample) alloc[h] <- 1L
    }
    return(alloc)
  }
  while (sum(alloc) < total_sample) {
    remaining <- total_sample - sum(alloc)
    capacity <- counts - alloc
    eligible <- capacity > 0
    effective <- ifelse(eligible, pmax(weights, 0), 0)
    if (sum(effective) <= 0) effective <- as.numeric(eligible)
    quota <- remaining * effective / sum(effective)
    add <- pmin(floor(quota), capacity)
    if (sum(add) == 0) {
      frac <- quota - floor(quota)
      h <- order(frac, decreasing = TRUE)[which(eligible[order(frac, decreasing = TRUE)])[1]]
      add[h] <- 1L
    }
    alloc <- alloc + as.integer(add)
  }
  alloc
}

resource_constrained_allocation <- function(counts, weights, costs, budget, minimum = 2L) {
  counts <- as.integer(counts)
  weights <- as.numeric(weights)
  costs <- as.numeric(costs)
  alloc <- integer(length(counts))
  desired_min <- ifelse(counts > 0, pmin(counts, minimum), 0)
  if (sum(desired_min * costs) <= budget) {
    alloc <- as.integer(desired_min)
  } else {
    spent <- 0
    for (h in order(pmax(weights, 0) / costs, decreasing = TRUE)) {
      if (counts[h] > 0 && spent + costs[h] <= budget + 1e-12) {
        alloc[h] <- 1L
        spent <- spent + costs[h]
      }
    }
  }
  remaining <- budget - sum(alloc * costs)
  capacity <- counts - alloc
  eligible <- capacity > 0
  effective <- ifelse(eligible, pmax(weights, 0), 0)
  if (sum(effective) <= 0) effective <- as.numeric(eligible)
  denom <- sum(effective * costs)
  fractional <- rep(0, length(counts))
  if (denom > 0 && remaining > 0) {
    continuous <- remaining * effective / denom
    add <- pmin(floor(continuous), capacity)
    alloc <- alloc + as.integer(add)
    remaining <- budget - sum(alloc * costs)
    fractional <- continuous - floor(continuous)
  }
  repeat {
    capacity <- counts - alloc
    affordable <- capacity > 0 & costs <= remaining + 1e-12
    if (!any(affordable)) break
    score <- ifelse(affordable, fractional + 1e-9 * pmax(weights, 0) / costs, -Inf)
    h <- which.max(score)
    alloc[h] <- alloc[h] + 1L
    remaining <- remaining - costs[h]
    fractional[h] <- max(0, fractional[h] - 1)
  }
  alloc
}

write_markdown_table <- function(data, path, digits = 3) {
  out <- data
  numeric_cols <- vapply(out, is.numeric, logical(1))
  out[numeric_cols] <- lapply(out[numeric_cols], function(x) {
    ifelse(is.na(x), "", formatC(x, digits = digits, format = "f"))
  })
  header <- paste0("| ", paste(names(out), collapse = " | "), " |")
  rule <- paste0("| ", paste(rep("---", ncol(out)), collapse = " | "), " |")
  rows <- apply(out, 1, function(x) paste0("| ", paste(x, collapse = " | "), " |"))
  writeLines(c(header, rule, rows), path, useBytes = TRUE)
}
