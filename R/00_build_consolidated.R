# ---------------------------------------------------------------------------
# BETO MCDA - build the consolidated data file from the raw answer sheets
#
# Reads the nine group answer sheets and writes
# Run from anywhere:  Rscript R/00_build_consolidated.R  (or source() it)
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

source(file.path("R", "functions.R"))

RAW_SHEET <- file.path("data-raw", "Answersheet - Breakout 2.xlsx")
OUT_CSV   <- file.path("data", "BETO_MCDA_consolidated.csv")
OUT_DIR   <- "outputs"

## Answer-sheet tabs, in the order they become columns G1 ... G9.
GROUP_TABS <- c(paste("Group", 1:8), "Group - mainroom")

## The criterion whose options were printed best-to-worst, and the groups that
## scored it in that printed direction.
REVERSED_CRITERION <- "Speed/Timeliness"
ASCENDING_GROUPS   <- "G2"

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(dirname(OUT_CSV), showWarnings = FALSE, recursive = TRUE)
stopifnot(file.exists(RAW_SHEET))


#' Pull the five option scores per criterion out of one group's tab
read_group_tab <- function(path, tab) {
  raw <- suppressMessages(
    readxl::read_excel(path, sheet = tab, col_names = FALSE,
                       .name_repair = "minimal")
  )
  label <- as.character(raw[[1]])
  value <- suppressWarnings(as.numeric(raw[[3]]))

  out <- stats::setNames(vector("list", length(CRITERIA)), unname(CRITERIA))
  current <- NA_character_
  taken <- 0L
  for (i in seq_along(label)) {
    lab <- trimws(label[i])
    if (is.na(lab)) next
    hit <- unname(CRITERIA)[startsWith(lab, paste0(unname(CRITERIA), ":"))]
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

#' Points each group allocated to the six criteria (row 2 of every tab)
read_group_points <- function(path, tab) {
  raw <- suppressMessages(
    readxl::read_excel(path, sheet = tab, col_names = FALSE, n_max = 2L,
                       col_types = "text", .name_repair = "minimal")
  )
  nm <- trimws(as.character(unlist(raw[1, ])))
  pt <- suppressWarnings(as.numeric(unlist(raw[2, ])))
  stats::setNames(pt[match(unname(CRITERIA), nm)], unname(CRITERIA))
}

#' Linear rescale onto 0-100
rescale_0_100 <- function(v) {
  rng <- range(v, na.rm = TRUE)
  if (diff(rng) == 0) return(v)
  (v - rng[1L]) / diff(rng) * 100
}


## --- read ------------------------------------------------------------------
scores <- lapply(GROUP_TABS, read_group_tab,   path = RAW_SHEET)
points <- lapply(GROUP_TABS, read_group_points, path = RAW_SHEET)
names(scores) <- names(points) <- paste0("G", seq_along(GROUP_TABS))
groups <- names(scores)

if (length(groups) != 9L) {
  stop("Expected 9 group tabs, found ", length(groups), call. = FALSE)
}


## --- steps 1 and 2: direction, then anchors --------------------------------
## `printed` records, for each final position, which answer-sheet option it is.
prepared <- stats::setNames(vector("list", length(CRITERIA)), unname(CRITERIA))
printed  <- stats::setNames(vector("list", length(CRITERIA)), unname(CRITERIA))

for (crit in unname(CRITERIA)) {
  reverse_here <- identical(crit, REVERSED_CRITERION)
  printed[[crit]] <- if (reverse_here) 5:1 else 1:5

  mat <- t(vapply(groups, function(g) {
    v <- as.numeric(scores[[g]][[crit]])
    if (length(v) != 5L || anyNA(v)) {
      stop("Group ", g, " has ", sum(!is.na(v)), " usable score(s) for ",
           crit, call. = FALSE)
    }
    if (reverse_here) {
      ## Read the direction from the sheet and stop if it disagrees with
      ## ASCENDING_GROUPS.
      descending <- v[1L] > v[length(v)]
      if (descending == (g %in% ASCENDING_GROUPS)) {
        stop("Group ", g, ": ", crit, " runs ",
             if (descending) "best-to-worst" else "worst-to-best",
             ", which contradicts ASCENDING_GROUPS. Check the answer sheet ",
             "before trusting this rebuild.", call. = FALSE)
      }
      if (descending) v <- rev(v)
    }
    ## A group that overwrote either anchor (first or last option) has its
    ## scores rescaled onto 0-100.
    if (!(v[1L] == 0 && v[5L] == 100)) v <- rescale_0_100(v)
    v
  }, numeric(5L)))

  dimnames(mat) <- list(groups, NULL)
  prepared[[crit]] <- mat
}


## --- step 3: order options by ascending mean -------------------------------
consolidated <- prepared
order_map <- list()

for (crit in unname(CRITERIA)) {
  m   <- colMeans(prepared[[crit]])
  idx <- order(m)                      # stable; ties keep the printed order
  consolidated[[crit]] <- prepared[[crit]][, idx, drop = FALSE]
  order_map[[crit]] <- data.frame(
    criterion        = crit,
    option           = 1:5,
    answersheet_option = printed[[crit]][idx],
    mean_score       = round(m[idx], 4),
    note             = if (identical(crit, REVERSED_CRITERION))
      paste("answersheet_option refers to the printed sheet;",
            paste(ASCENDING_GROUPS, collapse = ", "),
            "returned this criterion in the opposite direction") else "",
    stringsAsFactors = FALSE
  )
}

order_map <- do.call(rbind, order_map)
rownames(order_map) <- NULL


## --- assemble the CSV ------------------------------------------------------
crit_codes <- names(CRITERIA)                       # C1 ... C6
opt_block <- do.call(rbind, lapply(seq_along(CRITERIA), function(i) {
  m <- consolidated[[unname(CRITERIA)[i]]]          # 9 groups x 5 options
  out <- t(m)                                       # 5 options x 9 groups
  rownames(out) <- paste0(crit_codes[i], "O", 1:5)
  out
}))

weight_block <- vapply(groups, function(g) {
  unname(points[[g]][unname(WEIGHT_ROWS)])
}, numeric(length(WEIGHT_ROWS)))          # 6 criteria x 9 groups
rownames(weight_block) <- names(WEIGHT_ROWS)

totals <- colSums(weight_block)
if (any(abs(totals - POINTS_PER_GROUP) > 1e-8)) {
  stop("Criterion points do not sum to ", POINTS_PER_GROUP, " for: ",
       paste(groups[abs(totals - POINTS_PER_GROUP) > 1e-8], collapse = ", "),
       call. = FALSE)
}

out <- rbind(opt_block, weight_block)
colnames(out) <- groups

df <- data.frame(`Criteria / Option` = rownames(out), out,
                 check.names = FALSE, stringsAsFactors = FALSE)


## --- report any change against the committed file --------------------------
if (file.exists(OUT_CSV)) {
  old <- utils::read.csv(OUT_CSV, row.names = 1, check.names = FALSE,
                         fileEncoding = "UTF-8-BOM")
  shared <- intersect(rownames(old), rownames(out))
  changed <- shared[vapply(shared, function(r) {
    !isTRUE(all.equal(as.numeric(unlist(old[r, groups])),
                      as.numeric(out[r, groups]), tolerance = 1e-8))
  }, logical(1))]
  if (length(changed)) {
    message("Rows that differ from the committed file: ",
            paste(changed, collapse = ", "))
  } else {
    message("Rebuilt file is identical to the committed file.")
  }
}

## Binary connection so line endings are LF on every OS (Windows would
## otherwise write CRLF and every rebuild would show as a whole-file change).
local({
  con <- file(OUT_CSV, open = "wb")
  on.exit(close(con))
  utils::write.csv(df, con, row.names = FALSE, quote = FALSE)
})
utils::write.csv(order_map, file.path(OUT_DIR, "option_order_map.csv"),
                 row.names = FALSE)   # quoted: the note column contains commas

message("Written:")
message("  ", OUT_CSV)
message("  ", file.path(OUT_DIR, "option_order_map.csv"))
