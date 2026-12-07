# ---------------------------------------------------------------------------
# BETO MCDA - shared helpers
# "What makes a good diagnostic tool: an elicitation using an MCDA framework"
# ---------------------------------------------------------------------------

## Criterion codes as used in the consolidated data file --------------------
CRITERIA <- c(
  C1 = "Cost",
  C2 = "Ease of Testing",
  C3 = "Speed/Timeliness",
  C4 = "Performance",
  C5 = "Data Interpretation",
  C6 = "Generality"
)

## Row labels holding the criterion weights ---------------------------------
WEIGHT_ROWS <- c(
  "RS - C"   = "Cost",
  "RS - EoT" = "Ease of Testing",
  "RS - S/T" = "Speed/Timeliness",
  "RS - P"   = "Performance",
  "RS - DI"  = "Data Interpretation",
  "RS - G"   = "Generality"
)

## Points each group distributed across the six criteria --------------------
POINTS_PER_GROUP <- 20

## Options 1 and 5 were pre-filled at 0 and 100 on every answer sheet and are
## reported as fixed anchors.
ANCHORED_OPTIONS <- c(1L, 5L)


#' Read the consolidated workshop data
#'
#' Rows are looked up by name, so their order in the CSV does not matter.
#'
#' @param path Path to "BETO_MCDA_consolidated.csv".
#' @return A list with `options` (long data frame: criterion, option, group,
#'   score), `weights` (long data frame: criterion, group, points, weight)
#'   and `groups` (character vector of group column names).
read_mcda <- function(path) {
  dt <- utils::read.csv(path, row.names = 1, check.names = FALSE,
                        fileEncoding = "UTF-8-BOM")

  missing_weights <- setdiff(names(WEIGHT_ROWS), rownames(dt))
  if (length(missing_weights)) {
    stop("Weight rows missing from ", basename(path), ": ",
         paste(missing_weights, collapse = ", "), call. = FALSE)
  }

  opt_names <- grep("^C[0-9]+O[0-9]+$", rownames(dt), value = TRUE)
  if (!length(opt_names)) {
    stop("No option rows (CxOy) found in ", basename(path), call. = FALSE)
  }

  groups <- colnames(dt)

  ## --- option scores (0-100 scale, as elicited) ---------------------------
  parsed <- utils::strcapture(
    "^C([0-9]+)O([0-9]+)$", opt_names,
    proto = data.frame(criterion_no = integer(), option = integer())
  )
  options_long <- data.frame(
    criterion = unname(CRITERIA[paste0("C", parsed$criterion_no)]),
    criterion_no = parsed$criterion_no,
    option = parsed$option,
    dt[opt_names, , drop = FALSE],
    row.names = NULL,
    check.names = FALSE
  )
  options_long <- stats::reshape(
    options_long, direction = "long", varying = list(groups),
    v.names = "score", times = groups, timevar = "group", idvar = "row_id"
  )
  options_long$row_id <- NULL
  attr(options_long, "reshapeLong") <- NULL
  rownames(options_long) <- NULL

  ## --- criterion weights --------------------------------------------------
  w <- dt[names(WEIGHT_ROWS), , drop = FALSE]
  totals <- colSums(w)
  if (any(abs(totals - POINTS_PER_GROUP) > 1e-8)) {
    warning("Criterion points do not sum to ", POINTS_PER_GROUP,
            " for group(s): ",
            paste(groups[abs(totals - POINTS_PER_GROUP) > 1e-8],
                  collapse = ", "), call. = FALSE)
  }
  weights_long <- data.frame(
    criterion = unname(WEIGHT_ROWS[rownames(w)]),
    w, row.names = NULL, check.names = FALSE
  )
  weights_long <- stats::reshape(
    weights_long, direction = "long", varying = list(groups),
    v.names = "points", times = groups, timevar = "group", idvar = "row_id"
  )
  weights_long$row_id <- NULL
  weights_long$weight <- weights_long$points / POINTS_PER_GROUP
  attr(weights_long, "reshapeLong") <- NULL
  rownames(weights_long) <- NULL

  list(options = options_long, weights = weights_long, groups = groups)
}


#' Exact bootstrap distribution of a mean
#'
#' With nine groups the bootstrap distribution of the mean can be enumerated.
#' A resample is described by how many times each group appears in it; there
#' are choose(17, 8) = 24310 such count vectors, each with a known multinomial
#' probability. Enumerating them gives the bootstrap distribution exactly, so
#' the intervals have no Monte Carlo error and need no seed.
#'
#' @param n Sample size.
#' @return Integer matrix, n x choose(2n - 1, n - 1); each column is one
#'   resample expressed as counts per observation.
bootstrap_counts <- local({
  cache <- list()
  function(n) {
    key <- as.character(n)
    if (is.null(cache[[key]])) {
      ## Stars and bars: place n - 1 bars among n + n - 1 slots; the gaps
      ## between consecutive bars give the counts.
      bars <- utils::combn(2L * n - 1L, n - 1L)
      full <- rbind(0L, bars, 2L * n)
      cache[[key]] <<- diff(full) - 1L
    }
    cache[[key]]
  }
})


#' Mean with a 95% bootstrap percentile interval
#'
#' The resampling unit is the group (n = 9), matching the level at which
#' preferences were elicited. `method = "exact"` enumerates the bootstrap
#' distribution (see `bootstrap_counts`); `method = "mc"` draws `n_boot`
#' resamples with `sample()` and requires `set.seed()` for reproducibility.
#' Both use the same estimator (the inverse of the empirical distribution
#' function, `quantile` type 1), so they differ only by Monte Carlo error.
#'
#' @param x Numeric vector of group-level values.
#' @param method "exact" or "mc".
#' @param n_boot Number of replicates when `method = "mc"`.
#' @param probs Lower and upper percentile.
#' @return Named numeric vector: mean, lower, upper.
boot_mean_ci <- function(x, method = c("exact", "mc"), n_boot = 1000,
                         probs = c(0.025, 0.975)) {
  method <- match.arg(method)
  x <- as.numeric(x)
  x <- x[!is.na(x)]
  n <- length(x)
  if (n == 0L) return(c(mean = NA_real_, lower = NA_real_, upper = NA_real_))
  if (n == 1L) return(c(mean = x, lower = x, upper = x))

  ## A pre-filled anchor has the same value in every group, so its interval
  ## is that value.
  if (max(x) == min(x)) {
    return(c(mean = x[1L], lower = x[1L], upper = x[1L]))
  }

  if (method == "mc") {
    draws <- matrix(sample(x, size = n * n_boot, replace = TRUE), nrow = n_boot)
    means <- rowMeans(draws)
    return(c(mean  = mean(x),
             lower = unname(stats::quantile(means, probs[1L], type = 1)),
             upper = unname(stats::quantile(means, probs[2L], type = 1))))
  }

  counts <- bootstrap_counts(n)
  ## Multinomial probability of each resample, computed in logs.
  log_p <- lgamma(n + 1) - colSums(lgamma(counts + 1)) - n * log(n)
  value <- as.numeric(crossprod(counts, x)) / n

  o     <- order(value)
  value <- value[o]
  cdf   <- cumsum(exp(log_p[o]))
  cdf   <- cdf / cdf[length(cdf)]

  c(mean  = mean(x),
    lower = value[which.max(cdf >= probs[1L])],
    upper = value[which.max(cdf >= probs[2L])])
}


#' Bootstrap summary for every criterion x option cell
summarise_options <- function(mcda, method = "exact", n_boot = 1000) {
  s <- split(mcda$options, list(mcda$options$criterion_no, mcda$options$option),
             drop = TRUE)
  out <- do.call(rbind, lapply(s, function(d) {
    ci <- boot_mean_ci(d$score, method = method, n_boot = n_boot)
    data.frame(criterion = d$criterion[1L], criterion_no = d$criterion_no[1L],
               option = d$option[1L], mean = ci[["mean"]],
               lower = ci[["lower"]], upper = ci[["upper"]],
               anchored = d$option[1L] %in% ANCHORED_OPTIONS)
  }))
  rownames(out) <- NULL
  out$criterion <- factor(out$criterion, levels = unname(CRITERIA))
  out[order(out$criterion_no, out$option), ]
}


#' Bootstrap summary of criterion weights, expressed as percentages
summarise_weights <- function(mcda, method = "exact", n_boot = 1000) {
  s <- split(mcda$weights, mcda$weights$criterion)
  out <- do.call(rbind, lapply(s, function(d) {
    ci <- boot_mean_ci(d$weight * 100, method = method, n_boot = n_boot)
    data.frame(criterion = d$criterion[1L], mean = ci[["mean"]],
               lower = ci[["lower"]], upper = ci[["upper"]])
  }))
  rownames(out) <- NULL
  out$criterion <- factor(out$criterion, levels = unname(CRITERIA))
  out[order(-out$mean), ]
}


#' Format a mean and interval for tables, e.g. "17.2 (13.3 - 21.7)"
fmt_ci <- function(mean, lower, upper, digits = 1) {
  sprintf("%.*f (%.*f - %.*f)", digits, mean, digits, lower, digits, upper)
}
