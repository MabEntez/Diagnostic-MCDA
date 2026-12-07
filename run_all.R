# ---------------------------------------------------------------------------
# BETO MCDA - run the whole pipeline in order
#
#   00_build_consolidated.R    raw answer sheets -> data/
#   01_descriptive_analysis.R  figures + Supplementary Table 2 -> outputs/
#   02_verify_consolidation.R  check of the original workbook -> outputs/
#   03_build_presets.R         example diagnostics -> shiny/ (left as they
#                              are if the partner workbook is not found)
#
# From anywhere:  Rscript code/run_all.R
# Or in R / VS Code:  source("code/run_all.R")   (or open this file and Run Source)
#
# Script 02 lists seven Speed/Timeliness cells in the original workbook that
# only a complement (100 - x) explains. That is the expected output.
# ---------------------------------------------------------------------------

local({
  is_root <- function(p) file.exists(file.path(p, "R", "functions.R"))
  script <- sub("^--file=", "",
                grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (i in rev(seq_len(sys.nframe()))) {
    of <- sys.frame(i)$ofile
    if (!is.null(of)) { script <- of; break }
  }
  candidates <- c(if (length(script)) dirname(normalizePath(script[1L])),
                  ".", "..", "code")
  hit <- Filter(is_root, candidates)
  if (!length(hit)) {
    stop("Cannot find the BETO code/ folder (the one containing ",
         "R/functions.R). setwd() to it and try again.", call. = FALSE)
  }
  setwd(hit[[1L]])
})

local({
  needed  <- c("ggplot2", "readxl", "shiny")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Install the missing package(s) first:\n  install.packages(c(",
         paste0('"', missing, '"', collapse = ", "), "))", call. = FALSE)
  }
})

for (step in c("00_build_consolidated.R",
               "01_descriptive_analysis.R",
               "02_verify_consolidation.R",
               "03_build_presets.R")) {
  message("\n==================== ", step, " ====================")
  tryCatch(
    source(file.path("R", step), local = new.env(), echo = FALSE),
    error = function(e) {
      stop("Pipeline stopped in ", step, ": ", conditionMessage(e),
           call. = FALSE)
    }
  )
}

message("\nAll four steps finished. Outputs are in ",
        normalizePath("outputs"))
