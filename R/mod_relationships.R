# ==============================================================================
# Figures 3A & 3B: Explore Relationships Across Schools & Compare Boards
# Owner: Charlie
# Stylesheet: www/relationships.css
# Standalone test runner: dev/run_mod_relationships.R
# ==============================================================================
#
# DATA YOU CAN USE (passed in via `atlas_data` + `app_state$rel_context`):
# - `atlas_data$elementary`: 31,918 Elementary school-year rows (pre-filtered!)
#     Background measures (x-axis options, 0-1 scale):
#       pct_low_income, pct_no_credential, pct_not_english,
#       pct_new_non_english, pct_special_ed, pct_gifted
#     Achievement measures (y-axis options, 0-1 scale):
#       pct_g3_reading, pct_g3_writing, pct_g3_math,
#       pct_g6_reading, pct_g6_writing, pct_g6_math
#     Grouping / filter columns:
#       year, year_short, board_number, board_name, school_type,
#       school_number, school_name, enrolment, enrolment_status
# - `app_state$rel_context`: stores defaults & handoff board (`board_a`, `board_b`).
#
# Quick console inspection (run from the app_code root):
#   library(dplyr); source("R/00_config.R"); source("R/01_data_loader.R")
#   atlas_data <- load_atlas_data("data")
#   glimpse(atlas_data$elementary)
#   atlas_data$elementary |>
#     filter(year == "2024-2025", !is.na(pct_low_income), !is.na(pct_g3_reading)) |>
#     select(school_number, school_name, board_name, pct_low_income, pct_g3_reading) |>
#     head(10)
#
# STYLE HINTS (keep consistent with report.pdf & STYLE_GUIDE.md):
# - Wrap view in `div(class = "atlas-view", ...)`.
# - View tabs (Marker 10: "Explore relationships" vs "Compare boards") use
#   `.atlas-pill-tab` and `.is-active`.
# - Controls bar (Marker 11) uses `.atlas-panel` holding: Background measure,
#   Achievement measure, Grade (3 / 6), Subject (Reading / Writing / Math),
#   School year (`app_state$year`), and Geographic scope (3A) or Board A / B (3B).
# - Scatterplots use `atlas_data$elementary`, `+ theme_atlas()`, semi-transparent
#   dots (`alpha = 0.45`) with NO jitter, and an OLS summary line (`geom_smooth(method = "lm", se = FALSE)`).
# - In Figure 3B (`Compare boards`), show Board A (blue `ATLAS_PALETTE$school_a`)
#   and Board B (orange `ATLAS_PALETTE$school_b`) side by side with shared axes,
#   and include the footnote: "differences do not establish a board effect."
# - Clickable school points (Marker 12) can use `ggiraph` or `plotly`.
# ==============================================================================

rel_bg <- c(
  "Children in low-income households"     = "pct_low_income",
  "Parents without formal qualifications" = "pct_no_credential",
  "First language other than English"     = "pct_not_english",
  "Receiving special education services"  = "pct_special_ed",
  "Identified as gifted"                  = "pct_gifted"
)

rel_tests <- list(
  "3" = c(
    Reading = "pct_g3_reading",
    Writing = "pct_g3_writing",
    Mathematics = "pct_g3_math"
  ),
  "6" = c(
    Reading = "pct_g6_reading",
    Writing = "pct_g6_writing",
    Mathematics = "pct_g6_math"
  )
)

rel_board_a <- ATLAS_PALETTE$school_a
rel_board_b <- ATLAS_PALETTE$school_b
rel_focus <- ATLAS_PALETTE$focus

rel_name <- function(key) {
  names(rel_bg)[match(key, unname(rel_bg))]
}

rel_med <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 5) return(NA_real_)
  stats::median(x)
}

rel_pct <- function(x) {
  ifelse(is.finite(x), sprintf("%.1f%%", x), "No data")
}

# Pure helpers keep Figure 3's data contract explicit and make scope/trend
# rules testable without starting a Shiny session.
rel_filter_scope <- function(data, scope = "ALL") {
  if (is.null(scope) || !length(scope) || identical(scope, "ALL")) return(data)
  data[data$board_number %in% as.character(scope), , drop = FALSE]
}

rel_trend_points <- function(data, x_key, y_key = "result", selected = NULL) {
  if (!all(c(x_key, y_key) %in% names(data))) return(data[FALSE, , drop = FALSE])
  keep <- is.finite(data[[x_key]]) & is.finite(data[[y_key]])
  if (!is.null(selected)) keep <- keep & selected
  data[keep, , drop = FALSE]
}

rel_fit_line <- function(data, x_key, y_key = "result", selected = NULL) {
  points <- rel_trend_points(data, x_key, y_key, selected)
  if (nrow(points) < 5L || length(unique(points[[x_key]])) < 2L) {
    return(NULL)
  }
  stats::lm(y ~ x, data = data.frame(
    x = points[[x_key]],
    y = points[[y_key]]
  ))
}

rel_pick <- function(x, choices, fallback) {
  if (length(x) == 1L && x %in% choices) as.character(x) else fallback
}

rel_blank <- function(message) {
  graphics::par(family = "sans", mar = c(1, 1, 1, 1))
  graphics::plot.new()
  graphics::text(.5, .5, paste(strwrap(message, 43), collapse = "\n"),
                 col = "#53645B", cex = .95)
}


# ==================================================================
# UI
# ==================================================================

mod_relationships_ui <- function(id) {
  id_for <- shiny::NS(id)
  tags <- shiny::tags
  
  box <- function(...) tags$section(class = "r3-box", ...)
  more <- function(title, ...) {
    tags$details(tags$summary(title), tags$div(class = "r3-inside", ...))
  }
  txt <- function(key) shiny::textOutput(id_for(key))
  answer <- function(key) {
    tags$div(class = "r3-answer", shiny::uiOutput(id_for(key)))
  }
  pick <- function(key, label, choices = NULL) {
    shiny::selectInput(id_for(key), label, choices, selectize = FALSE)
  }
  slider <- function(key, label, value) {
    shiny::sliderInput(id_for(key), label, min = 0, max = 100,
                       value = value, step = 1, post = "%", width = "100%")
  }
  
  tags$div(
    class = "atlas-view r3-view",
    
    shiny::actionButton(id_for("back"), "Back to comparison", class = "atlas-btn-ghost"),
    tags$div(class = "atlas-kicker", "STEP 3 / EXPLORE PATTERNS"),
    tags$h2("Do schools serving similar communities report similar achievement?"),
    
    shiny::tabsetPanel(
      id = id_for("tab"), type = "pills",
      shiny::tabPanel("Explore Ontario", value = "explore"),
      shiny::tabPanel("Compare boards", value = "boards"),
      shiny::tabPanel("Gaps over time", value = "time")
    ),
    
    # Always show current settings. Hide the controls until requested.
    box(
      tags$div(class = "r3-context", txt("context")),
      more(
        "Change year, grade, assessment, or scope",
        shiny::fluidRow(
          shiny::conditionalPanel(
            "input.tab !== 'time'", ns = id_for,
              shiny::column(2, pick("year", "School year"))
          ),
            shiny::column(2, pick("grade", "Grade", names(rel_tests))),
            shiny::column(2, pick("test", "Assessment", rel_tests[["3"]])),
            shiny::column(3, pick("bg", "Group schools by", rel_bg)),
            shiny::conditionalPanel(
              "input.tab === 'explore'", ns = id_for,
              shiny::column(3, pick("scope", "Geographic scope"))
            )
        )
      )
    ),
    
    # The same group is carried from 3A into 3B.
    shiny::conditionalPanel(
      "input.tab !== 'time'", ns = id_for,
      box(
        txt("group_label"),
        slider("band", "Drag to highlight a background range", c(10, 20)),
        more(
          "Add a second background condition",
          pick("second", "Second indicator", c("None" = "none", rel_bg[-1])),
          shiny::conditionalPanel(
            "input.second && input.second !== 'none'", ns = id_for,
            slider("band2", "Second range", c(0, 100))
          )
        )
      )
    ),
    
    # Figure 3A
    shiny::conditionalPanel(
      "input.tab === 'explore'", ns = id_for,
      box(
        tags$h3("What does this relationship look like across Ontario?"),
        tags$div(class = "r3-benchmark",
          tags$div(answer("ontario_answer"), txt("benchmark")),
          tags$aside(class = "r3-province-card", `aria-label` = "Ontario medians",
            tags$h4("Ontario medians"),
            txt("province_year"),
            tags$div(class = "r3-province-current",
              shiny::textOutput(id_for("province_test"), inline = TRUE),
              tags$strong(shiny::textOutput(id_for("province_median"), inline = TRUE))
            ),
            more("Other assessments", shiny::tableOutput(id_for("province_medians")))
          )
        ),

        shiny::plotOutput(
          id_for("ontario_plot"), height = "400px",
          click = shiny::clickOpts(id_for("ontario_click")),
          hover = shiny::hoverOpts(id_for("ontario_hover"),
                                   delay = 100, delayType = "debounce")
        ),
        
        tags$p(class = "r3-help",
               "Each dot is one school. Purple dots match your selected range. Click a dot, or hover, for school details."),
        tags$div(
          class = "r3-selected-school",
          `aria-live` = "polite",
          txt("school_detail")
        ),
        shiny::checkboxInput(id_for("trend"), "Show trend for highlighted schools", FALSE),
        shiny::actionButton(id_for("go_boards"), "Compare this group across boards", class = "atlas-btn-primary")
      )
    ),
    
    # Figure 3B
    shiny::conditionalPanel(
      "input.tab === 'boards'", ns = id_for,
      box(
        tags$h3("How do the two boards' student backgrounds compare?"),
        
        shiny::fluidRow(
          shiny::column(6, pick("a", "Board A")),
          shiny::column(6, pick("b", "Board B"))
        ),
        
        answer("board_indicator_answer"),
        
        shiny::plotOutput(
          id_for("board_indicator_plot"), height = "360px"
        ),
        
        tags$p(class = "r3-help",
               "Each row uses the same 0-100% scale. The connector shows the difference between the two boards."),
        
        more("See exact percentages and school counts",
             shiny::tableOutput(id_for("board_indicator_table")))
      ),
      
      box(
        tags$h3("Does the achievement pattern differ between these boards?"),
        answer("board_answer"),
        txt("axis_label"),
        
        shiny::fluidRow(
          shiny::column(6, shiny::plotOutput(
            id_for("plot_a"), height = "325px",
            click = shiny::clickOpts(id_for("plot_a_click")),
            hover = shiny::hoverOpts(id_for("plot_a_hover"), delay = 100, delayType = "debounce")
          ), txt("plot_a_detail")),
          shiny::column(6, shiny::plotOutput(
            id_for("plot_b"), height = "325px",
            click = shiny::clickOpts(id_for("plot_b_click")),
            hover = shiny::hoverOpts(id_for("plot_b_hover"), delay = 100, delayType = "debounce")
          ), txt("plot_b_detail"))
        ),
        
        tags$p(class = "r3-help",
               "Coloured dots match your background range. Both boards use the same axes."),
        
        more("Choose the horizontal axis manually",
             pick("axis", "Scatterplot indicator", rel_bg)),
        
        more("See achievement medians and school counts",
             shiny::tableOutput(id_for("board_table")))
      )
    ),
    
    # Time comparison
    shiny::conditionalPanel(
      "input.tab === 'time'", ns = id_for,
      box(
        tags$h3("Has the difference between groups changed over time?"),
        pick("region", "Compare schools in"),
        slider("cuts", "Choose the lower and higher cutoffs", c(5, 20)),
        txt("time_rule"),
        answer("time_answer"),
        shiny::plotOutput(id_for("timeline"), height = "350px"),
        tags$p(class = "r3-help",
               "Below zero: the higher-share group had a lower median result. Schools can change groups each year."),
        more("See yearly results and school counts",
             shiny::tableOutput(id_for("time_table")))
      )
    ),
    
    more("How to interpret these results", txt("note"))
  )
}


# ==================================================================
# Server
# ==================================================================

mod_relationships_server <- function(id, app_state, atlas_data) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Figure 3 is defined over elementary schools in the report. Keep the
    # fallback for standalone fixtures that only provide `schools`.
    d <- as.data.frame(if (!is.null(atlas_data$elementary)) {
      atlas_data$elementary
    } else {
      atlas_data$schools
    })
    metrics <- unique(c(unname(rel_bg), unname(unlist(rel_tests))))
    required <- c("year", "board_number", "board_name", "school_name", metrics)
    missing <- setdiff(required, names(d))
    
    if (length(missing)) {
      stop("Missing columns in atlas_data$schools: ", paste(missing, collapse = ", "))
    }
    
    # Work on a local copy. The team's original data stays unchanged.
    for (k in metrics) {
      if (!is.numeric(d[[k]]) && !all(is.na(d[[k]]))) {
        stop("Expected a numeric percentage column: ", k)
      }
      v <- as.numeric(d[[k]])
      if (any(v < 0 | v > 1, na.rm = TRUE)) {
        stop("Expected values from 0 to 1 in the prepared column: ", k)
      }
      d[[k]] <- round(100 * v, 8)
    }
    
    d$year <- as.character(d$year)
    d$board_number <- as.character(d$board_number)
    years <- sort(unique(stats::na.omit(d$year)))
    
    b <- unique(d[c("board_number", "board_name")])
    b <- b[stats::complete.cases(b), , drop = FALSE]
    b <- b[order(b$board_name), , drop = FALSE]
    b <- b[!duplicated(b$board_number), , drop = FALSE]
    boards <- stats::setNames(b$board_number, as.character(b$board_name))
    
    if (!length(years) || length(boards) < 2) {
      stop("Figure 3 needs at least one school year and two boards.")
    }
    
    board_name <- function(key) names(boards)[match(key, unname(boards))]
    bold <- function(x) shiny::tags$strong(x)
    
    set_choices <- function(id, choices, selected) {
      shiny::updateSelectInput(session, id, choices = choices, selected = selected)
    }
    
    # ---------------------- Navigation and inputs ----------------------
    
    shiny::observeEvent(TRUE, {
      ctx <- app_state$rel_context
      a <- rel_pick(ctx$board_a, boards, unname(boards[1]))
      others <- setdiff(unname(boards), a)
      
      set_choices("a", boards, a)
      set_choices("b", boards, rel_pick(ctx$board_b, others, others[1]))
      set_choices("year", years, rel_pick(app_state$year, years, tail(years, 1)))
      set_choices("region", c("All Ontario" = "ALL", boards), "ALL")
      set_choices("scope", c("All Ontario" = "ALL", boards),
                  rel_pick(ctx$scope, c("ALL", unname(boards)), "ALL"))
    }, once = TRUE)
    
    shiny::observeEvent(input$back, {
      navigate_back(app_state, fallback = "compare")
    })
    
    shiny::observeEvent(input$year, {
      if (input$year %in% years && !identical(input$year, app_state$year)) {
        app_state$year <- input$year
      }
    })
    
    shiny::observeEvent(app_state$year, {
      yr <- as.character(app_state$year)
      if (length(yr) == 1 && yr %in% years && !identical(yr, input$year)) {
        shiny::updateSelectInput(session, "year", selected = yr)
      }
    })
    
    shiny::observeEvent(input$grade, {
      v <- rel_tests[[input$grade]]
      set_choices("test", v, unname(v[1]))
    })
    
    shiny::observeEvent(input$bg, {
      choices <- c("None" = "none", rel_bg[rel_bg != input$bg])
      set_choices("second", choices, rel_pick(input$second, choices, "none"))
      shiny::updateSelectInput(session, "axis", selected = input$bg)
    })
    
    shiny::observeEvent(input$go_boards, {
      shiny::updateSelectInput(session, "axis", selected = input$bg)
      shiny::updateTabsetPanel(session, "tab", selected = "boards")
    })
    
    test_name <- shiny::reactive({
      shiny::req(input$grade, input$test)
      v <- rel_tests[[input$grade]]
      shiny::req(input$test %in% v)
      paste("Grade", input$grade, names(v)[match(input$test, v)])
    })
    
    output$context <- shiny::renderText({
      shiny::req(input$tab, input$bg)
      period <- if (input$tab == "time") "All available years" else shiny::req(input$year)
      paste(period, test_name(), rel_name(input$bg), sep = " | ")
    })
    
    second_key <- shiny::reactive({
      k <- input$second
      if (is.null(k) || identical(k, input$bg)) "none" else k
    })
    
    output$group_label <- shiny::renderText({
      shiny::req(input$bg, input$band)
      s <- sprintf("%s: %g-%g%%", rel_name(input$bg), input$band[1], input$band[2])
      if (second_key() != "none") {
        shiny::req(input$band2)
        s <- paste0(s, "; ", rel_name(second_key()), ": ",
                    input$band2[1], "-", input$band2[2], "%")
      }
      paste("Highlighted group:", s)
    })
    
    assessed <- shiny::reactive({
      test_name()
      shiny::req(input$year)
      z <- rel_filter_scope(d, input$scope)
      keep <- z$year %in% input$year & is.finite(z[[input$test]])
      z <- z[keep, , drop = FALSE]
      z$result <- z[[input$test]]
      z
    })
    
    # The group definition is independent of the board comparison axis.
    cohort <- shiny::reactive({
      shiny::req(input$bg, input$band)
      z <- assessed()
      x <- z[[input$bg]]
      valid <- is.finite(x)
      selected <- valid & x >= input$band[1] & x <= input$band[2]
      
      k <- second_key()
      if (k != "none") {
        shiny::req(input$band2)
        v <- z[[k]]
        valid <- valid & is.finite(v)
        selected <- selected & valid & v >= input$band2[1] & v <= input$band2[2]
      }
      
      z$selected <- selected
      z[which(valid), , drop = FALSE]
    })
    
    
    # ---------------------- Figure 3A: Ontario ----------------------
    
    output$ontario_answer <- shiny::renderUI({
      z <- cohort()
      v <- z$result[z$selected]
      n <- length(v)
      
      if (n < 5) {
        return(shiny::span(sprintf(
          "%d schools match. Widen the range to see a group summary.", n
        )))
      }
      
      q <- as.numeric(stats::quantile(v, c(.25, .5, .75)))
      shiny::span(
        format(n, big.mark = ","), " schools match. Median result: ",
        bold(rel_pct(q[2])), ". The middle half range from ",
        sprintf("%.1f%% to %.1f%%.", q[1], q[3])
      )
    })
    
    output$province_year <- shiny::renderText({
      scope_label <- if (is.null(input$scope) || identical(input$scope, "ALL")) {
        "All reporting schools"
      } else {
        paste(board_name(input$scope), "reporting schools")
      }
      paste(fmt_year_short_ascii(shiny::req(input$year)), "|", scope_label)
    })
    output$province_test <- shiny::renderText(test_name())
    output$province_median <- shiny::renderText(rel_pct(rel_med(assessed()$result)))
    output$province_medians <- shiny::renderTable({
      shiny::req(input$year)
      shiny::req(input$test)
      rows <- rel_filter_scope(d, input$scope)
      rows <- rows[rows$year %in% input$year, , drop = FALSE]
      do.call(rbind, lapply(names(rel_tests), function(g) {
        keys <- rel_tests[[g]]
        keys <- keys[keys != input$test]
        if (!length(keys)) return(NULL)
        data.frame(Grade = g, Assessment = names(keys),
                   "Ontario median" = vapply(unname(keys), function(k)
                     rel_pct(rel_med(rows[[k]])), character(1)),
                   check.names = FALSE, row.names = NULL)
      }))
    }, rownames = FALSE)
    output$benchmark <- shiny::renderText({
      z <- cohort()
      m <- rel_med(z$result[z$selected])
      p <- rel_med(assessed()$result)
      if (!is.finite(m) || !is.finite(p)) return("")
      if (abs(m - p) < .05) return(sprintf("The Ontario median is also %.1f%%.", p))
      
      sprintf("The highlighted median is %.1f percentage points %s the Ontario median of %.1f%%.",
              abs(m - p), if (m > p) "above" else "below", p)
    })
    
    x_limit <- function(x) {
      x <- x[is.finite(x)]
      if (!length(x)) 100 else max(10, 10 * ceiling(max(x) / 10))
    }
    
    scatter <- function(z, key, title, colour, xmax, trend = FALSE,
                        overall_trend = TRUE) {
      z <- z[is.finite(z[[key]]) & is.finite(z$result), , drop = FALSE]
      if (!nrow(z)) return(rel_blank("No schools report both measures."))
      
      x <- z[[key]]
      y <- z$result
      keep <- z$selected
      
      graphics::par(family = "sans", mar = c(4.2, 4.1, 2.7, 1), mgp = c(2.5, .7, 0))
      graphics::plot(
        NA_real_, NA_real_, type = "n",
        xlim = c(-1, xmax + 1), ylim = c(-1, 101),
        xlab = paste0(rel_name(key), " (%)"), ylab = if (identical(input$grade, "10")) "First-attempt OSSLT pass rate (%)" else "Students meeting the standard (%)",
        main = title, cex.main = .95, cex.lab = .85, bty = "l",
        xaxt = "n", yaxt = "n", xaxs = "i", yaxs = "i"
      )
      
      yt <- seq(0, 100, 25)
      xt <- pretty(c(0, xmax), n = 5)
      graphics::axis(1, at = xt[xt >= 0 & xt <= xmax], cex.axis = .8)
      graphics::axis(2, at = yt, las = 1, cex.axis = .8)
      graphics::abline(h = yt, col = "#E6ECE7", lwd = .8)
      
      graphics::points(x[!keep], y[!keep], pch = 16, cex = .65,
                       col = grDevices::adjustcolor("#87958D", alpha.f = .28))
      graphics::points(x[keep], y[keep], pch = 21, cex = .78, col = colour,
                       bg = grDevices::adjustcolor(colour, alpha.f = .60))
      
      draw_fit <- function(which, col, lwd = 2, lty = 1) {
        fit <- rel_fit_line(data.frame(x = x, y = y), "x", "y", which)
        if (is.null(fit)) return(invisible(NULL))
        xx <- range(x[which])
        yy <- stats::predict(fit, newdata = data.frame(x = xx))
        graphics::lines(xx, yy, col = col, lwd = lwd, lty = lty)
      }
      if (isTRUE(overall_trend)) draw_fit(rep(TRUE, length(x)), "#263D32", 2)
      if (isTRUE(trend)) draw_fit(keep, colour, 2, 2)
    }
    
    output$ontario_plot <- shiny::renderPlot({
      z <- cohort()
      n <- nrow(z)
      scope_label <- if (identical(input$scope, "ALL") || is.null(input$scope)) {
        "All Ontario"
      } else {
        board_name(input$scope)
      }
      scatter(z, input$bg,
              paste0(test_name(), " | ", scope_label, " | ", fmt_year_short_ascii(input$year),
                     " (", format(n, big.mark = ","), " schools)"),
              rel_focus, x_limit(z[[input$bg]]), isTRUE(input$trend))
    }, res = 96, alt = paste(
      "Scatterplot of Ontario elementary schools, with background percentage on the",
      "horizontal axis and the percent meeting the selected provincial standard on",
      "the vertical axis. Each point is one school; highlighted points match the",
      "selected background range."
    ))
    
    output$school_detail <- shiny::renderText({
      h <- if (!is.null(input$ontario_click)) input$ontario_click else input$ontario_hover
      if (is.null(h)) return("")
      z <- cohort()
      if (!nrow(z)) return("")
      
      z$hover_x <- z[[input$bg]]
      near <- shiny::nearPoints(
        z, h, xvar = "hover_x", yvar = "result", threshold = 8, maxpoints = 1
      )
      if (!nrow(near)) return("")
      
      sprintf("%s | %s | %s: %.1f%% | %s: %.1f%%",
              near$school_name[1], near$board_name[1],
              rel_name(input$bg), near$hover_x[1],
              test_name(), near$result[1])
    })
    
    
    # ---------------------- Figure 3B: aligned board indicators ----------------------
    
    pair <- shiny::reactive({
      shiny::req(input$a, input$b)
      c(input$a, input$b)
    })
    
    indicator_keys <- unname(rel_bg[1:4])

    indicator_data <- shiny::reactive({
      ids <- pair()
      z <- cohort()
      z <- z[z$selected, , drop = FALSE]
      do.call(rbind, lapply(indicator_keys, function(k) {
        a <- z[[k]][z$board_number %in% ids[1]]
        b <- z[[k]][z$board_number %in% ids[2]]
        data.frame(
          key = k, indicator = rel_name(k), A = rel_med(a), B = rel_med(b),
          nA = sum(is.finite(a)), nB = sum(is.finite(b))
        )
      }))
    })
    
    output$board_indicator_answer <- shiny::renderUI({
      ids <- pair()
      if (ids[1] == ids[2]) return(shiny::span("Choose two different boards."))
      
      s <- indicator_data()
      gap <- abs(s$A - s$B)
      if (!any(is.finite(gap))) {
        return(shiny::span("No indicator has five reporting schools in both boards."))
      }
      
      biggest <- max(gap, na.rm = TRUE)
      if (biggest < .05) {
        return(shiny::span("The reported board medians match to one decimal place."))
      }
      
      winners <- which(is.finite(gap) & abs(gap - biggest) < 1e-8)
      if (length(winners) > 1) {
        return(shiny::span(
          "The largest difference is ", bold(sprintf("%.1f percentage points", biggest)),
          ", shared by ", length(winners), " indicators."
        ))
      }
      
      i <- winners[1]
      shiny::span(
        "Largest difference: ", bold(rel_name(s$key[i])), ". ",
        board_name(ids[1]), ": ", rel_pct(s$A[i]), "; ",
        board_name(ids[2]), ": ", rel_pct(s$B[i]), "."
      )
    })
    
    output$board_indicator_plot <- shiny::renderPlot({
      ids <- pair()
      if (ids[1] == ids[2]) return(rel_blank("Choose two different boards."))
      s <- indicator_data()
      if (!any(is.finite(c(s$A, s$B)))) {
        return(rel_blank("Not enough reporting schools to draw a board comparison."))
      }
      s$y <- rev(seq_len(nrow(s)))
      graphics::par(family = "sans", mar = c(4.2, 11, 2.5, 1),
                    mgp = c(2.4, .7, 0))
      graphics::plot(
        NA_real_, NA_real_, type = "n", xlim = c(0, 100),
        ylim = c(.5, nrow(s) + .5), axes = FALSE, xaxs = "i", yaxs = "i",
        xlab = "Reported percentage", ylab = ""
      )
      x_ticks <- seq(0, 100, 25)
      graphics::axis(1, at = x_ticks, labels = paste0(x_ticks, "%"), cex.axis = .8)
      graphics::axis(2, at = s$y, labels = s$indicator, las = 1, cex.axis = .78,
                     tick = FALSE)
      graphics::abline(v = x_ticks, col = "#E1E8E3", lwd = .8)
      ok <- is.finite(s$A) & is.finite(s$B)
      graphics::segments(s$A[ok], s$y[ok], s$B[ok], s$y[ok],
                         col = "#B9C8C0", lwd = 3)
      graphics::points(s$A, s$y, pch = 16, col = rel_board_a, cex = 1.25)
      graphics::points(s$B, s$y, pch = 18, col = rel_board_b, cex = 1.35)
      graphics::legend(
        "top", legend = c(board_name(ids[1]), board_name(ids[2])),
        col = c(rel_board_a, rel_board_b), pch = c(16, 18),
        lwd = 2, bty = "n", horiz = TRUE, cex = .8
      )
    }, res = 96, alt = paste(
      "Aligned dot plot comparing two school board medians across student background",
      "measures on a shared 0 to 100 percent scale. Circles are Board A, diamonds are",
      "Board B, and connectors show the difference."
    ))
    
    output$board_indicator_table <- shiny::renderTable({
      ids <- pair()
      if (ids[1] == ids[2]) return(NULL)
      s <- indicator_data()
      data.frame(
        Indicator = s$indicator,
        "A: median (%)" = s$A, "A: schools" = s$nA,
        "B: median (%)" = s$B, "B: schools" = s$nB,
        check.names = FALSE
      )
    }, digits = 1, na = "No data", rownames = FALSE)
    
    
    # ---------------------- Board achievement comparison ----------------------
    
    board_rows <- shiny::reactive({
      ids <- pair()
      z <- cohort()
      z[z$board_number %in% ids, , drop = FALSE]
    })
    
    board_stats <- shiny::reactive({
      ids <- pair()
      z <- board_rows()
      
      one <- function(v, name) {
        a <- v$result[v$board_number %in% ids[1]]
        b <- v$result[v$board_number %in% ids[2]]
        ma <- rel_med(a)
        mb <- rel_med(b)
        data.frame(Group = name, A_n = length(a), A = ma,
                   B_n = length(b), B = mb, Gap = ma - mb)
      }
      
      rbind(one(z, "All eligible schools"),
            one(z[z$selected, , drop = FALSE], "Highlighted schools"))
    })
    
    output$board_answer <- shiny::renderUI({
      ids <- pair()
      if (ids[1] == ids[2]) return(shiny::span("Choose two different boards."))
      
      s <- board_stats()
      if (!is.finite(s$Gap[1])) return(shiny::span("One board has fewer than five eligible schools."))
      if (!is.finite(s$Gap[2])) {
        return(shiny::span("One board has fewer than five highlighted schools. Widen the range."))
      }
      
      shiny::span(
        "The board medians are ", sprintf("%.1f points", abs(s$Gap[1])),
        " apart overall and ", bold(sprintf("%.1f points", abs(s$Gap[2]))),
        " apart within your highlighted group."
      )
    })
    
    output$board_table <- shiny::renderTable({
      ids <- pair()
      if (ids[1] == ids[2]) return(NULL)
      s <- board_stats()
      names(s) <- c("Group", "A: schools", "A: median (%)", "B: schools",
                    "B: median (%)", "A minus B (points)")
      s
    }, digits = 1, na = "No data", rownames = FALSE)
    
    output$axis_label <- shiny::renderText({
      shiny::req(input$axis)
      paste("Horizontal axis:", rel_name(input$axis), "| Outcome:", test_name())
    })
    
    draw_board <- function(id, colour) {
      ids <- pair()
      if (ids[1] == ids[2]) return(rel_blank("Choose two different boards."))
      shiny::req(input$axis)
      z <- board_rows()
      k <- input$axis
      one <- z[z$board_number %in% id, , drop = FALSE]
      
      scatter(one, k,
              paste0(board_name(id), " (", format(nrow(one), big.mark = ","),
                     " schools)"),
              colour, x_limit(z[[k]]), overall_trend = TRUE)
    }
    
    output$plot_a <- shiny::renderPlot(
      draw_board(input$a, rel_board_a), res = 96,
      alt = paste(
        "Scatterplot of schools in Board A, with the selected background measure on",
        "the horizontal axis and achievement percentage on the vertical axis. Each",
        "point is one school; a line summarizes the overall association."
      )
    )
    output$plot_b <- shiny::renderPlot(
      draw_board(input$b, rel_board_b), res = 96,
      alt = paste(
        "Scatterplot of schools in Board B, with the selected background measure on",
        "the horizontal axis and achievement percentage on the vertical axis. Each",
        "point is one school; a line summarizes the overall association."
      )
    )

    board_detail <- function(h, id) {
      if (is.null(h) || is.null(h$x) || is.null(h$y)) return("")
      z <- board_rows()
      z <- z[z$board_number %in% id, , drop = FALSE]
      if (!nrow(z)) return("")
      z$hover_x <- z[[input$axis]]
      near <- shiny::nearPoints(z, h, xvar = "hover_x", yvar = "result",
                                threshold = 8, maxpoints = 1)
      if (!nrow(near)) return("")
      sprintf("%s | %s | %s: %.1f%% | %s: %.1f%%",
              near$school_name[1], near$board_name[1],
              rel_name(input$axis), near$hover_x[1], test_name(), near$result[1])
    }

    output$plot_a_detail <- shiny::renderText({
      h <- if (!is.null(input$plot_a_click)) input$plot_a_click else input$plot_a_hover
      board_detail(h, input$a)
    })
    output$plot_b_detail <- shiny::renderText({
      h <- if (!is.null(input$plot_b_click)) input$plot_b_click else input$plot_b_hover
      board_detail(h, input$b)
    })
    
    
    # ---------------------- Gaps over time ----------------------
    
    output$time_rule <- shiny::renderText({
      shiny::req(input$cuts, input$bg)
      sprintf("%s: lower group <= %g%%; higher group >= %g%%.",
              rel_name(input$bg), input$cuts[1], input$cuts[2])
    })
    
    gaps <- shiny::reactive({
      test_name()
      shiny::req(input$bg, input$cuts, input$region)
      
      z <- if (input$region == "ALL") d else d[d$board_number %in% input$region, , drop = FALSE]
      
      do.call(rbind, lapply(years, function(yr) {
        s <- z[z$year %in% yr, , drop = FALSE]
        x <- s[[input$bg]]
        y <- s[[input$test]]
        ok <- is.finite(x) & is.finite(y)
        lo <- y[ok & x <= input$cuts[1]]
        hi <- y[ok & x >= input$cuts[2]]
        
        skip <- yr %in% c("2019-2020", "2020-2021") ||
          input$cuts[1] >= input$cuts[2]
        
        a <- if (skip) NA_real_ else rel_med(lo)
        b <- if (skip) NA_real_ else rel_med(hi)
        
        data.frame(
          Year = yr,
          Lower_n = if (skip) NA_integer_ else length(lo),
          Higher_n = if (skip) NA_integer_ else length(hi),
          Lower = a, Higher = b, Gap = b - a
        )
      }))
    })
    
    output$time_answer <- shiny::renderUI({
      shiny::req(input$cuts)
      if (input$cuts[1] >= input$cuts[2]) {
        return(shiny::span("Separate the two cutoffs to compare distinct groups."))
      }
      
      s <- gaps()
      s <- s[is.finite(s$Gap), , drop = FALSE]
      if (!nrow(s)) return(shiny::span("No year has five reporting schools in both groups."))
      
      v <- tail(s, 1)
      if (abs(v$Gap) < .05) {
        return(shiny::span(v$Year, ": the two medians match to one decimal place."))
      }
      
      shiny::span(
        v$Year, ": the higher-share group's median was ",
        bold(sprintf("%.1f percentage points %s",
                     abs(v$Gap), if (v$Gap < 0) "lower" else "higher")), "."
      )
    })
    
    output$timeline <- shiny::renderPlot({
      s <- gaps()
      ok <- is.finite(s$Gap)
      if (!any(ok)) return(rel_blank("No comparable results for these cutoffs."))
      
      x <- seq_len(nrow(s))
      yrange <- range(c(0, s$Gap[ok]))
      pad <- max(1, diff(yrange) * .12)
      graphics::par(family = "sans", mar = c(4.6, 4.2, 2, 1), mgp = c(2.6, .7, 0))
      graphics::plot(
        x, s$Gap, type = "n", xaxt = "n", xlab = "",
        ylab = "Median gap (percentage points)",
        main = test_name(), cex.main = .95, bty = "l",
        ylim = yrange + c(-pad, pad)
      )
      graphics::axis(1, at = x, labels = fmt_year_short_ascii(s$Year), cex.axis = .78)
      graphics::abline(h = 0, col = "#86958C", lty = 2)
      
      # Keep missing assessment years and the income-source break visible.
      starts <- c(TRUE, !head(ok, -1)) |
        (input$bg == "pct_low_income" & s$Year == "2022-2023")
      seg <- cumsum(starts)
      for (g in unique(seg[ok])) {
        use <- which(ok & seg == g)
        if (length(use) > 1) {
          graphics::lines(x[use], s$Gap[use], col = rel_focus, lwd = 2)
        }
      }
      graphics::points(x[ok], s$Gap[ok], pch = 16, col = rel_focus, cex = 1.1)
    }, res = 96, alt = paste(
      "Line chart showing the annual median achievement gap between the selected",
      "lower-share and higher-share school groups. The horizontal axis is school year",
      "and the vertical axis is percentage-point difference; values below zero mean",
      "the higher-share group had a lower median result. Schools may change groups",
      "from year to year."
    ))
    
    output$time_table <- shiny::renderTable({
      s <- gaps()
      names(s) <- c("Year", "Lower: schools", "Higher: schools",
                    "Lower median (%)", "Higher median (%)", "Gap (points)")
      s
    }, digits = 1, na = "No data", rownames = FALSE)
    
    output$note <- shiny::renderText({
      shiny::req(input$tab)
      extra <- switch(
        input$tab,
        explore = "The Ontario median includes all schools reporting the selected assessment.",
        boards = paste(
          "Board indicator values are medians for highlighted schools reporting the assessment.",
          "Every row uses the same 0-100% scale.",
          "The achievement comparison uses schools with the required grouping data."
        ),
        time = paste(
          "The series skips 2019-20 and 2020-21.",
          "Low-income trends are split at the 2022-23 source change."
        )
      )
      paste("Each school counts once. Group summaries require five reporting schools.",
            extra, "These comparisons do not establish cause and effect.")
    })
  })
}
