# ---------------------------------------------------------------------------
# BETO MCDA - diagnostic comparison app
#
# Scores a diagnostic tool against the six elicited criteria by looking up
# the value of the chosen option level for each criterion and combining
# them with the elicited criterion weights. Uncertainty comes from
# resampling the nine workshop groups.
#
# The preset diagnostics are examples described by BETO partners;
# R/03_build_presets.R maps them to option levels.
#
# Run from the repository root:  shiny::runApp("shiny")
# ---------------------------------------------------------------------------

library(shiny)

`%||%` <- function(a, b) if (is.null(a)) b else a

## Works whether the app is launched from the repository root
## (shiny::runApp("shiny")) or from inside the shiny/ directory.
repo_root <- local({
  hit <- Filter(function(p) file.exists(file.path(p, "R", "functions.R")),
                c(".", ".."))
  if (!length(hit)) {
    stop("Cannot locate R/functions.R; run the app from the repository root.",
         call. = FALSE)
  }
  hit[[1L]]
})

source(file.path(repo_root, "R", "functions.R"))

DATA_FILE    <- file.path(repo_root, "data", "BETO_MCDA_consolidated.csv")
PRESET_FILE  <- file.path(repo_root, "shiny", "diagnostics_presets.csv")
DESC_FILE    <- file.path(repo_root, "data", "option_descriptions.csv")
N_BOOT       <- 1000
N_OPTIONS    <- 5L
CUSTOM_SLOTS <- c("Custom 1", "Custom 2")

mcda <- read_mcda(DATA_FILE)

## Wide lookup tables: rows = option level, cols = group -------------------
value_lookup <- lapply(stats::setNames(seq_along(CRITERIA), unname(CRITERIA)),
                       function(ci) {
  d <- mcda$options[mcda$options$criterion_no == ci, ]
  m <- matrix(NA_real_, nrow = N_OPTIONS, ncol = length(mcda$groups),
              dimnames = list(seq_len(N_OPTIONS), mcda$groups))
  m[cbind(d$option, match(d$group, mcda$groups))] <- d$score
  m
})

weight_lookup <- local({
  m <- matrix(NA_real_, nrow = length(CRITERIA), ncol = length(mcda$groups),
              dimnames = list(unname(CRITERIA), mcda$groups))
  m[cbind(match(mcda$weights$criterion, unname(CRITERIA)),
          match(mcda$weights$group, mcda$groups))] <- mcda$weights$weight
  m
})

## Option descriptions (Table 1 of the paper), consolidated order ----------
descriptions <- utils::read.csv(DESC_FILE, check.names = FALSE,
                                stringsAsFactors = FALSE)

describe <- function(crit, level) {
  descriptions$description[descriptions$criterion == crit &
                           descriptions$option == level]
}

## Dropdown choices: shown as "3. <description>", returned as the level.
option_choices <- function(crit) {
  d <- descriptions[descriptions$criterion == crit, , drop = FALSE]
  d <- d[order(d$option), , drop = FALSE]
  stats::setNames(d$option, paste0(d$option, ". ", d$description))
}

presets <- if (file.exists(PRESET_FILE)) {
  utils::read.csv(PRESET_FILE, check.names = FALSE)
} else {
  data.frame(Diagnostic = character())
}

criterion_input_id <- function(slot, criterion) {
  paste0(make.names(slot), "__", make.names(criterion))
}


## ---------------------------------------------------------------------------
## Radar plot
## ---------------------------------------------------------------------------

draw_radar <- function(boot_mat, labels, main = NULL, max_score = 100,
                       band_col = "steelblue", line_col = "steelblue4") {
  n <- nrow(boot_mat)
  lower <- apply(boot_mat, 1, stats::quantile, probs = 0.025, na.rm = TRUE)
  mid   <- rowMeans(boot_mat, na.rm = TRUE)
  upper <- apply(boot_mat, 1, stats::quantile, probs = 0.975, na.rm = TRUE)

  ## Start at 12 o'clock and go clockwise.
  angles <- pi / 2 - seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]
  axis_col <- grDevices::adjustcolor("black", alpha.f = 0.15)

  ## Set par() before plot.new() so the margins apply to this plot.
  op <- graphics::par(mar = c(3, 3, 5, 3), xpd = TRUE, pty = "s")
  on.exit(graphics::par(op), add = TRUE)

  plot.new()
  plot.window(xlim = c(-1.35, 1.35) * max_score,
              ylim = c(-1.35, 1.35) * max_score, asp = 1)

  circle <- seq(0, 2 * pi, length.out = 256)
  for (r in seq(20, max_score, by = 20)) {
    graphics::lines(r * cos(circle), r * sin(circle), col = axis_col)
  }
  for (i in seq_len(n)) {
    graphics::lines(c(0, max_score * cos(angles[i])),
                    c(0, max_score * sin(angles[i])), col = axis_col)
  }
  graphics::text(rep(0, 5), seq(20, max_score, by = 20),
                 labels = seq(20, max_score, by = 20),
                 col = "grey45", cex = 0.7, adj = c(1.2, -0.2))

  close_up <- function(v) c(v, v[1L])
  graphics::polygon(
    x = c(close_up(lower * cos(angles)), rev(close_up(upper * cos(angles)))),
    y = c(close_up(lower * sin(angles)), rev(close_up(upper * sin(angles)))),
    border = NA, col = grDevices::adjustcolor(band_col, alpha.f = 0.25)
  )
  graphics::lines(close_up(mid * cos(angles)), close_up(mid * sin(angles)),
                  col = line_col, lwd = 2)
  graphics::points(mid * cos(angles), mid * sin(angles), pch = 16,
                   col = line_col, cex = 0.8)

  graphics::text((max_score + 16) * cos(angles),
                 (max_score + 16) * sin(angles),
                 labels = strwrap_vec(labels, 12), cex = 0.85)

  ## Wrap long diagnostic names.
  if (!is.null(main)) {
    graphics::title(main = strwrap_vec(main, 45), cex.main = 0.95, line = 1.5)
  }
}

strwrap_vec <- function(x, width) {
  vapply(x, function(s) paste(strwrap(s, width = width), collapse = "\n"),
         character(1), USE.NAMES = FALSE)
}


## ---------------------------------------------------------------------------
## UI
## ---------------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("BETO - diagnostic tool comparison"),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      selectizeInput(
        "chosen", "Choose up to two diagnostics to compare:",
        choices  = c(presets$Diagnostic, CUSTOM_SLOTS),
        multiple = TRUE,
        options  = list(maxItems = 2, placeholder = "Select one or two")
      ),
      numericInput("seed", "Random seed", value = 2024, min = 1, step = 1),
      helpText(
        "The examples were described by BETO partners and are illustrative. ",
        "Choose a custom slot to describe your own diagnostic by picking, ",
        "for each criterion, the option that fits it best; 1 is the least ",
        "desirable and 5 the most. Intervals come from resampling the nine ",
        "workshop groups."
      ),
      uiOutput("custom_inputs")
    ),
    mainPanel(
      width = 8,
      plotOutput("radar", height = "520px"),
      tags$hr(),
      tableOutput("scores"),
      tags$h4("Option chosen for each criterion"),
      tableOutput("profile")
    )
  )
)


## ---------------------------------------------------------------------------
## Server
## ---------------------------------------------------------------------------

server <- function(input, output, session) {

  criteria <- unname(CRITERIA)

  output$custom_inputs <- renderUI({
    slots <- intersect(CUSTOM_SLOTS, input$chosen)
    if (!length(slots)) return(NULL)
    do.call(tagList, lapply(slots, function(slot) {
      tagList(
        tags$h4(slot),
        lapply(criteria, function(crit) {
          selectInput(criterion_input_id(slot, crit), crit,
                      choices = option_choices(crit), selected = 3,
                      width = "100%")
        })
      )
    }))
  })

  ## Selected diagnostics as a data frame of option levels ------------------
  selected <- reactive({
    req(input$chosen)
    rows <- list()

    preset_rows <- presets[presets$Diagnostic %in% input$chosen, , drop = FALSE]
    if (nrow(preset_rows)) rows[[length(rows) + 1L]] <- preset_rows

    for (slot in intersect(CUSTOM_SLOTS, input$chosen)) {
      ids <- vapply(criteria, criterion_input_id, character(1), slot = slot)
      ## The inputs are rendered asynchronously; wait for them to exist.
      req(all(vapply(ids, function(id) !is.null(input[[id]]), logical(1))))
      vals <- vapply(ids, function(id) as.numeric(input[[id]]), numeric(1))
      rows[[length(rows) + 1L]] <- data.frame(
        Diagnostic = slot, as.list(stats::setNames(vals, criteria)),
        check.names = FALSE
      )
    }

    out <- do.call(rbind, rows)
    validate(need(nrow(out) > 0, "Select at least one diagnostic."))
    ## Keep the order in which the user picked them, so plots and tables
    ## line up with the selection box.
    out <- out[order(match(out$Diagnostic, input$chosen)), , drop = FALSE]

    levels_ok <- vapply(criteria, function(crit) {
      v <- out[[crit]]
      all(!is.na(v) & v == round(v) & v >= 1 & v <= N_OPTIONS)
    }, logical(1))
    validate(need(all(levels_ok),
                  sprintf("Every criterion must be a whole number from 1 to %d.",
                          N_OPTIONS)))
    out
  })

  ## Bootstrap over groups ---------------------------------------------------
  ## Each replicate resamples the nine groups with replacement and takes the
  ## mean, as in the paper, so the interval describes uncertainty in the mean
  ## score.
  bootstrapped <- reactive({
    df <- selected()
    set.seed(input$seed %||% 2024)
    groups <- mcda$groups
    n_g    <- length(groups)
    idx    <- matrix(sample.int(n_g, n_g * N_BOOT, replace = TRUE), nrow = n_g)

    boot_mean <- function(per_group) colMeans(matrix(per_group[idx], nrow = n_g))

    lapply(seq_len(nrow(df)), function(i) {
      levels_chosen <- vapply(criteria, function(crit) df[i, crit], numeric(1))

      ## criteria x groups: the value each group placed on the chosen level
      group_vals <- vapply(seq_along(criteria), function(k) {
        value_lookup[[criteria[k]]][levels_chosen[k], groups]
      }, numeric(n_g))
      group_vals <- t(group_vals)
      rownames(group_vals) <- criteria

      ## criteria x N_BOOT matrix of bootstrapped mean option values
      boot_mat <- t(vapply(criteria, function(crit) boot_mean(group_vals[crit, ]),
                           numeric(N_BOOT)))
      rownames(boot_mat) <- criteria

      ## Weighted total for each group, using that group's own weights, then
      ## bootstrapped.
      group_total <- colSums(group_vals * weight_lookup[criteria, groups,
                                                        drop = FALSE])
      overall <- boot_mean(group_total)

      list(
        name     = as.character(df$Diagnostic[i]),
        boot_mat = boot_mat,
        overall  = c(mean = mean(group_total),
                     lower = unname(stats::quantile(overall, 0.025, type = 1)),
                     upper = unname(stats::quantile(overall, 0.975, type = 1)))
      )
    })
  })

  output$radar <- renderPlot({
    res <- bootstrapped()
    op <- graphics::par(mfrow = c(1, length(res)))
    on.exit(graphics::par(op), add = TRUE)
    for (r in res) {
      draw_radar(r$boot_mat, labels = rownames(r$boot_mat), main = r$name)
    }
  })

  output$scores <- renderTable({
    res <- bootstrapped()
    data.frame(
      Diagnostic = vapply(res, `[[`, character(1), "name"),
      `Overall score (0-100)` = vapply(res, function(r) {
        fmt_ci(r$overall[["mean"]], r$overall[["lower"]], r$overall[["upper"]])
      }, character(1)),
      check.names = FALSE
    )
  }, striped = TRUE, width = "100%")

  output$profile <- renderTable({
    df  <- selected()
    out <- data.frame(Criterion = criteria, check.names = FALSE)
    for (i in seq_len(nrow(df))) {
      out[[as.character(df$Diagnostic[i])]] <- vapply(criteria, function(crit) {
        paste0(df[i, crit], ". ", describe(crit, df[i, crit]))
      }, character(1), USE.NAMES = FALSE)
    }
    out
  }, striped = TRUE, width = "100%")
}

shinyApp(ui = ui, server = server)
