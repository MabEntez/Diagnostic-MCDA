# ---------------------------------------------------------------------------
# BETO MCDA - descriptive analysis and manuscript figures
#
# Reproduces the criterion weights (Figure 1), the option value functions
# (Figure 2) and Supplementary Table 2.
#
# Run from anywhere:  Rscript R/01_descriptive_analysis.R  (or source() it)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(ggplot2)
})

## --- work from the code/ folder, wherever this was started from -------------
## Rscript, source() and line-by-line runs from BETO/, code/ or code/R/ all
## end up in code/, so the relative paths below resolve.
local({
  is_root <- function(p) file.exists(file.path(p, "R", "functions.R"))
  script <- sub("^--file=", "",
                grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (i in rev(seq_len(sys.nframe()))) {
    of <- sys.frame(i)$ofile
    if (!is.null(of)) { script <- of; break }
  }
  candidates <- c(if (length(script)) dirname(dirname(normalizePath(script[1L]))),
                  ".", "..", "code")
  hit <- Filter(is_root, candidates)
  if (!length(hit)) {
    stop("Cannot find the BETO code/ folder (the one containing ",
         "R/functions.R). setwd() to it and try again.", call. = FALSE)
  }
  if (normalizePath(hit[[1L]]) != normalizePath(getwd())) {
    setwd(hit[[1L]])
    message("Working directory set to ", getwd())
  }
})

source(file.path("R", "functions.R"))

## Bootstrap settings -------------------------------------------------------
## Intervals are 95% bootstrap percentile intervals, resampling groups
## (n = 9).
METHOD  <- "exact"
SEED    <- 2024
N_BOOT  <- 1000
DATA    <- file.path("data", "BETO_MCDA_consolidated.csv")
OUT_DIR <- "outputs"

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
if (METHOD == "mc") set.seed(SEED)

mcda <- read_mcda(DATA)

message("Groups: ", length(mcda$groups), " (", paste(mcda$groups, collapse = ", "), ")")

## ---------------------------------------------------------------------------
## Criterion weights (Figure 1)
## ---------------------------------------------------------------------------
weights <- summarise_weights(mcda, method = METHOD, n_boot = N_BOOT)
print(weights, row.names = FALSE, digits = 3)

weights$criterion <- factor(weights$criterion,
                            levels = weights$criterion[order(-weights$mean)])

fig_weights <- ggplot(weights, aes(x = criterion, y = mean)) +
  geom_col(fill = "tomato3", alpha = 0.8) +
  geom_errorbar(aes(ymin = lower, ymax = upper),
                width = 0.4, colour = "black", alpha = 0.9, linewidth = 0.8) +
  labs(
    title    = "Criteria scoring",
    subtitle = "Means with 95% bootstrap intervals (resampling unit: group, n = 9)",
    x        = "Criterion",
    y        = "Relative weight (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title  = element_text(size = 14),
    plot.title  = element_text(size = 18)
  )

ggsave(file.path(OUT_DIR, "Figure_1_criteria_weights.tiff"), fig_weights,
       width = 6.0, height = 4.0, dpi = 300, compression = "lzw")

## ---------------------------------------------------------------------------
## Option value functions (Figure 2)
## ---------------------------------------------------------------------------
options_summary <- summarise_options(mcda, method = METHOD, n_boot = N_BOOT)
print(options_summary, row.names = FALSE, digits = 3)

fig_options <- ggplot(options_summary, aes(x = option, y = mean, group = 1)) +
  geom_line(linewidth = 1, colour = "steelblue") +
  geom_point(aes(shape = anchored), size = 3, colour = "steelblue") +
  geom_errorbar(aes(ymin = lower, ymax = upper),
                width = 0.2, colour = "black", alpha = 0.9, linewidth = 0.8) +
  scale_shape_manual(
    values = c(`FALSE` = 16, `TRUE` = 1),
    labels = c(`FALSE` = "Elicited", `TRUE` = "Pre-filled anchor"),
    name   = NULL
  ) +
  scale_x_continuous(breaks = sort(unique(options_summary$option))) +
  labs(
    title    = "Sub-criteria scores",
    subtitle = "Means with 95% bootstrap intervals",
    x        = "Option number",
    y        = "Option value (0-100)"
  ) +
  facet_wrap(~ criterion, ncol = 3) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.x = element_line(colour = "grey90", linetype = "dashed"),
    strip.text         = element_text(face = "bold"),
    legend.position    = "bottom"
  )

ggsave(file.path(OUT_DIR, "Figure_2_option_scores.tiff"), fig_options,
       width = 6.27, height = 4.48, dpi = 300, compression = "lzw")

## ---------------------------------------------------------------------------
## Supplementary Table 2
## ---------------------------------------------------------------------------
weight_lookup <- stats::setNames(
  fmt_ci(weights$mean, weights$lower, weights$upper),
  as.character(weights$criterion)
)

supp <- data.frame(
  Criterion       = as.character(options_summary$criterion),
  `Criterion weight mean (95% CI)` =
    ifelse(options_summary$option == 1L,
           weight_lookup[as.character(options_summary$criterion)], ""),
  Option          = paste("Option", options_summary$option),
  `Option score mean (95% CI)` =
    ifelse(options_summary$anchored,
           sprintf("%.0f (anchor)", options_summary$mean),
           fmt_ci(options_summary$mean, options_summary$lower,
                  options_summary$upper)),
  check.names = FALSE
)
supp$Criterion[options_summary$option != 1L] <- ""

utils::write.csv(supp, file.path(OUT_DIR, "Supplementary_Table_2.csv"),
                 row.names = FALSE, quote = FALSE)

message("Written to ", normalizePath(OUT_DIR), ":")
message("  Figure_1_criteria_weights.tiff")
message("  Figure_2_option_scores.tiff")
message("  Supplementary_Table_2.csv")
