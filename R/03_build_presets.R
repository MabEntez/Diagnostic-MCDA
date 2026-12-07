# ---------------------------------------------------------------------------
# BETO MCDA - build the example diagnostics for the Shiny app
#
# BETO partners described diagnostics by choosing, for each criterion, the
# option description from the answer sheet that fitted best. This script
# takes the diagnostics listed in EXAMPLES, matches each description to
# data/option_descriptions.csv (the wording of Table 1, in worst-to-best
# order) and writes the option levels (1-5) to shiny/diagnostics_presets.csv.
# Each description has to match exactly one option, or the script stops.
#
# The partner workbook is not in this repository because the individual
# partner files carry contributor names. Only its first seven columns
# (diagnostic and the six criteria) are read. If the workbook is not found,
# shiny/diagnostics_presets.csv is left as it is.
#
# Run from anywhere:  Rscript R/03_build_presets.R  (or source() it)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages(library(readxl))

## --- work from the code/ folder, wherever this was started from -------------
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

DESCRIPTIONS <- file.path("data", "option_descriptions.csv")
PRESETS      <- file.path("shiny", "diagnostics_presets.csv")

## Looked for in this order: a copy in data-raw/ (git-ignored), then the
## project folder's example-diagnostics/ next to code/.
WORKBOOKS <- c(file.path("data-raw", "Example Diagnostics.xlsx"),
               file.path("..", "example-diagnostics", "Example Diagnostics.xlsx"))

## Examples included in the app, in display order. Left: the name in the
## partner workbook. Right: the name shown in the app.
EXAMPLES <- c(
  "Kato Katz (Schistosomiasis)" = "Kato-Katz",
  "Poc CCA (Schistosomiasis)"   = "POC-CCA",
  "PCR"                         = "PCR",
  "LAMP"                        = "LAMP",
  "Sanger sequencing"           = "Sanger sequencing",
  "Minion sequencing"           = "MinION sequencing"
)

#' Normalise option text for matching
#'
#' Corrects the answer-sheet spellings that differ from Table 1 and evens out
#' the spacing around punctuation.
normalise <- function(x) {
  x <- tolower(x)
  fixes <- c("interpretated"    = "interpreted",
             "equiptment"       = "equipment",
             "alieviating"      = "alleviating",
             "multiples stages" = "multiple stages",
             "at the time same" = "at the same time")
  for (k in names(fixes)) x <- gsub(k, fixes[[k]], x, fixed = TRUE)
  x <- gsub("\\s+", " ", x, perl = TRUE)
  x <- gsub("\\s+([,.;/)])", "\\1", x, perl = TRUE)
  x <- gsub("([/(])\\s+", "\\1", x, perl = TRUE)
  gsub("^[ .]+|[ .]+$", "", x, perl = TRUE)
}

build_presets <- function(workbook) {
  crit <- unname(CRITERIA)
  desc <- utils::read.csv(DESCRIPTIONS, check.names = FALSE,
                          stringsAsFactors = FALSE)

  raw <- suppressMessages(readxl::read_excel(
    workbook, sheet = 1, col_names = FALSE, col_types = "text",
    range = readxl::cell_cols("A:G"), .name_repair = "minimal"
  ))
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)

  header <- trimws(unname(unlist(raw[1L, 2:7])))
  if (!identical(header, crit)) {
    stop("Columns B:G of ", workbook, " are not the six criteria in the ",
         "expected order: ", paste(header, collapse = ", "), call. = FALSE)
  }

  ## A diagnostic row names the diagnostic and describes all six criteria.
  ## This skips the instruction row and the option list further down.
  keep <- seq_len(nrow(raw)) > 1L &
          !is.na(raw[[1L]]) &
          stats::complete.cases(raw[, 2:7])
  rows <- raw[keep, , drop = FALSE]
  if (!nrow(rows)) stop("No diagnostics found in ", workbook, call. = FALSE)

  rows[[1L]] <- trimws(gsub("\\s+", " ", rows[[1L]]))
  missing <- setdiff(names(EXAMPLES), rows[[1L]])
  if (length(missing)) {
    stop("Not found in ", workbook, ": ", paste(missing, collapse = "; "),
         call. = FALSE)
  }
  rows <- rows[match(names(EXAMPLES), rows[[1L]]), , drop = FALSE]
  rows[[1L]] <- unname(EXAMPLES)

  levels <- matrix(NA_integer_, nrow(rows), length(crit),
                   dimnames = list(NULL, crit))
  for (k in seq_along(crit)) {
    lookup <- desc[desc$criterion == crit[k], , drop = FALSE]
    keys   <- normalise(lookup$description)
    if (length(keys) != 5L || anyDuplicated(keys)) {
      stop(DESCRIPTIONS, " must give five distinct descriptions for ",
           crit[k], call. = FALSE)
    }
    hit <- match(normalise(rows[[k + 1L]]), keys)
    if (anyNA(hit)) {
      stop("No ", crit[k], " option matches the description given for: ",
           paste(rows[[1L]][is.na(hit)], collapse = "; "), call. = FALSE)
    }
    levels[, k] <- lookup$option[hit]
  }

  out <- data.frame(Diagnostic = rows[[1L]],
                    levels, check.names = FALSE, stringsAsFactors = FALSE)

  if (file.exists(PRESETS)) {
    old <- utils::read.csv(PRESETS, check.names = FALSE,
                           stringsAsFactors = FALSE)
    if (identical(old, out)) {
      message("Presets unchanged.")
    } else {
      message("Presets rewritten: ", nrow(out), " diagnostics (previously ",
              nrow(old), ").")
    }
  }
  utils::write.csv(out, PRESETS, row.names = FALSE)
  message("Written ", PRESETS, " from ", workbook)
  invisible(out)
}

workbook <- WORKBOOKS[file.exists(WORKBOOKS)][1L]
if (is.na(workbook)) {
  message("Partner workbook not found (looked for ",
          paste(WORKBOOKS, collapse = " and "), "); ", PRESETS,
          " left as committed.")
} else {
  build_presets(workbook)
}
