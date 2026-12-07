# ---------------------------------------------------------------------------
# BETO MCDA - check the original consolidation workbook against the answer
# sheets
#
# data-raw/"BETO - MDCA Consolidated.xlsx" is the workbook in which the group
# scores were first consolidated by hand. For every criterion and group, this
# script finds the transformation that turns the group's answer-sheet scores
# into the workbook values:
#
#   as-is                  scores used as returned
#   rescaled               rescaled linearly onto 0-100 (anchors not used)
#   reversed               option order reversed to run from worst to best
#   reversed + rescaled    both of the above
#   COMPLEMENTED (100-x)   each score replaced by 100 - x
#
# A complement keeps each score with its original option description, so the
# values run against the descriptions. The output lists every cell explained
# only by a complement; in this workbook there are seven, all for
# Speed/Timeliness. The analysis does not use this workbook:
# R/00_build_consolidated.R builds data/ from the answer sheets.
#
# Run from anywhere:  Rscript R/02_verify_consolidation.R  (or source() it)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages(library(readxl))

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

RAW_SHEET  <- file.path("data-raw", "Answersheet - Breakout 2.xlsx")
CONSOL_XLS <- file.path("data-raw", "BETO - MDCA Consolidated.xlsx")
CONSOL_TAB <- "Group Relative Scores"

## Answer-sheet tabs, in the order they became columns G1 ... G9.
## Tabs "Group 9" and "Group 10" were never completed; the ninth group in the
## consolidated file is the main-room group.
GROUP_TABS <- c(paste("Group", 1:8), "Group - mainroom")

## Criterion names as printed on the answer sheet. Defined here so that this
## check does not depend on R/functions.R.
CRITERIA <- c("Cost", "Ease of Testing", "Speed/Timeliness",
              "Performance", "Data Interpretation", "Generality")

TOL <- 1e-8


#' Pull the five option scores per criterion out of one group's tab
read_group_tab <- function(path, tab) {
  raw <- suppressMessages(
    readxl::read_excel(path, sheet = tab, col_names = FALSE,
                       .name_repair = "minimal")
  )
  label <- as.character(raw[[1]])
  value <- suppressWarnings(as.numeric(raw[[3]]))

  out <- stats::setNames(vector("list", length(CRITERIA)), CRITERIA)
  current <- NA_character_
  taken <- 0L
  for (i in seq_along(label)) {
    lab <- trimws(label[i])
    if (is.na(lab)) next
    hit <- CRITERIA[startsWith(lab, paste0(CRITERIA, ":"))]
    if (length(hit) == 1L) {
      current <- hit
      taken <- 0L
      next
    }
    if (!is.na(current) && startsWith(lab, "Option ") && taken < 5L) {
      taken <- taken + 1L
      out[[current]][taken] <- value[i]
    }
  }
  out
}

rescale_01 <- function(v) {
  rng <- range(v, na.rm = TRUE)
  if (diff(rng) == 0) return(v)
  (v - rng[1L]) / diff(rng) * 100
}

#' Which transformation, if any, maps `raw` onto `consolidated`?
classify <- function(raw, consolidated) {
  candidates <- list(
    "as-is"                = raw,
    "reversed"             = rev(raw),
    "rescaled"             = rescale_01(raw),
    "reversed + rescaled"  = rescale_01(rev(raw)),
    "COMPLEMENTED (100-x)" = 100 - raw
  )
  hit <- names(candidates)[vapply(
    candidates,
    function(v) length(v) == length(consolidated) &&
      all(abs(v - consolidated) < TOL, na.rm = TRUE) &&
      !anyNA(v) && !anyNA(consolidated),
    logical(1)
  )]
  if (!length(hit)) return("UNEXPLAINED")
  ## For a symmetric score vector, reversing and complementing give the same
  ## result; report it as reversed.
  if ("as-is" %in% hit) return("as-is")
  if ("reversed" %in% hit) return("reversed")
  if ("rescaled" %in% hit) return("rescaled")
  if ("reversed + rescaled" %in% hit) return("reversed + rescaled")
  hit[1L]
}


## --- read both sides --------------------------------------------------------
dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
stopifnot(file.exists(RAW_SHEET), file.exists(CONSOL_XLS))

raw_by_group <- lapply(GROUP_TABS, read_group_tab, path = RAW_SHEET)
names(raw_by_group) <- paste0("G", seq_along(GROUP_TABS))

consol <- suppressMessages(
  readxl::read_excel(CONSOL_XLS, sheet = CONSOL_TAB)
)
consol <- as.data.frame(consol)
rownames(consol) <- consol[[1L]]
consol[[1L]] <- NULL


## --- compare ----------------------------------------------------------------
results <- do.call(rbind, lapply(seq_along(CRITERIA), function(ci) {
  do.call(rbind, lapply(seq_along(raw_by_group), function(gi) {
    raw <- raw_by_group[[gi]][[CRITERIA[ci]]]
    con <- as.numeric(consol[paste0("C", ci, "O", 1:5), gi])
    data.frame(
      criterion = CRITERIA[ci],
      group     = names(raw_by_group)[gi],
      raw       = paste(raw, collapse = ", "),
      consolidated = paste(con, collapse = ", "),
      transformation = classify(raw, con),
      stringsAsFactors = FALSE
    )
  }))
}))

cat("\nTransformations applied during consolidation, by criterion:\n\n")
print(table(results$criterion, results$transformation))

problems <- subset(results,
                   transformation %in% c("UNEXPLAINED", "COMPLEMENTED (100-x)"))

if (nrow(problems) == 0L) {
  cat("\nAll criterion x group cells reconcile with a valid transformation.\n")
} else {
  cat("\n", nrow(problems), " cell(s) match no valid ",
      "consolidation step:\n\n", sep = "")
  print(problems, row.names = FALSE)
  cat("\nA complement (100 - x) keeps each score with its original option\n",
      "description, so the values run against the descriptions. Reversing\n",
      "the option order gives different values whenever the scores are not\n",
      "symmetric.\n", sep = "")
}

invisible(utils::write.csv(results,
                           file.path("outputs", "consolidation_audit.csv"),
                           row.names = FALSE))
cat("\nFull audit written to outputs/consolidation_audit.csv\n")
cat("The analysis uses data/BETO_MCDA_consolidated.csv, which\n",
    "R/00_build_consolidated.R builds from the answer sheets.\n", sep = "")
