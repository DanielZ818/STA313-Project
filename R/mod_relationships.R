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

rel_bg <- stats::setNames(
  c("pct_low_income", "pct_no_credential", "pct_not_english", "pct_special_ed", "pct_gifted"),
  unname(ATLAS_MEASURE_SHORT_LABELS[c(
    "pct_low_income", "pct_no_credential", "pct_not_english", "pct_special_ed", "pct_gifted"
  )])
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
  if (is.null(scope) || !length(scope) || "ALL" %in% as.character(scope)) return(data)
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

rel_year_short_ascii <- function(year) {
  if (exists("fmt_year_short_ascii", mode = "function")) {
    return(fmt_year_short_ascii(year))
  }
  sub("^(\\d{4})-\\d{2}(\\d{2})$", "\\1-\\2", as.character(year))
}

rel_blank <- function(message) {
  ggplot2::ggplot() +
    ggplot2::annotate(
      "text", x = 0.5, y = 0.5,
      label = paste(strwrap(message, 46), collapse = "\n"),
      colour = ATLAS_PALETTE$ink_muted, size = 4
    ) +
    ggplot2::xlim(0, 1) +
    ggplot2::ylim(0, 1) +
    ggplot2::theme_void() +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = ATLAS_PALETTE$surface, colour = NA),
      plot.background = ggplot2::element_rect(fill = ATLAS_PALETTE$surface, colour = NA)
    )
}


# ==================================================================
# UI
# ==================================================================

mod_relationships_ui <- function(id) {
  id_for <- shiny::NS(id)
  tags <- shiny::tags
  
  box <- function(...) tags$section(class = "atlas-card r3-box", ...)
  more <- function(title, ...) {
    tags$div(
      class = "r3-section",
      tags$div(class = "r3-section-title", title),
      tags$div(class = "r3-inside", ...)
    )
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
    
    tags$div(
      class = "d-flex justify-content-between align-items-start flex-wrap gap-2 mb-3",
      tags$div(
        tags$div(class = "atlas-kicker", "STEP 3 / EXPLORE PATTERNS"),
        tags$h1(class = "atlas-title", "Do schools serving similar communities report similar achievement?"),
        tags$p(
          class = "atlas-subtitle mb-1",
          "Elementary schools only (Grades 3 & 6). A median is the middle result across schools: half are above it and half below. Trend slopes summarize how achievement tends to vary with community background."
        ),
        tags$p(
          class = "atlas-next-step mb-0",
          tags$strong("Choose a view below: "),
          "province-wide patterns (Explore Ontario), head-to-head boards (Compare boards), or multi-year trends (Gaps over time)."
        )
      ),
      shiny::actionButton(id_for("back"), shiny::HTML("&larr; Back to comparison"), class = "atlas-btn-ghost")
    ),
    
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
        tags$div(
          class = "r3-controls-row",
          shiny::conditionalPanel(
            "input.tab !== 'time'", ns = id_for,
            class = "r3-ctrl r3-ctrl-year",
            pick("year", "School year")
          ),
          tags$div(class = "r3-ctrl r3-ctrl-grade", pick("grade", "Grade", names(rel_tests))),
          tags$div(class = "r3-ctrl r3-ctrl-test", pick("test", "Assessment", rel_tests[["3"]])),
          tags$div(class = "r3-ctrl r3-ctrl-bg", pick("bg", "Group schools by", rel_bg)),
          shiny::conditionalPanel(
            "input.tab === 'explore'", ns = id_for,
            class = "r3-ctrl r3-ctrl-scope",
            shinyWidgets::pickerInput(
              inputId = id_for("scope"),
              label = "Geographic scope",
              choices = NULL,
              multiple = TRUE,
              width = "100%",
              options = shinyWidgets::pickerOptions(
                actionsBox = TRUE,
                selectAllText = "Select all",
                deselectAllText = "All Ontario (clear)",
                noneSelectedText = "All Ontario",
                selectedTextFormat = "values",
                multipleSeparator = ", ",
                liveSearch = TRUE,
                liveSearchPlaceholder = "Search school board...",
                dropupAuto = FALSE
              )
            )
          ),
          shiny::conditionalPanel(
            "input.tab === 'time'", ns = id_for,
            class = "r3-ctrl r3-ctrl-scope",
            shinyWidgets::pickerInput(
              inputId = id_for("region"),
              label = "Geographic scope",
              choices = NULL,
              multiple = TRUE,
              width = "100%",
              options = shinyWidgets::pickerOptions(
                actionsBox = TRUE,
                selectAllText = "Select all",
                deselectAllText = "All Ontario (clear)",
                noneSelectedText = "All Ontario",
                selectedTextFormat = "values",
                multipleSeparator = ", ",
                liveSearch = TRUE,
                liveSearchPlaceholder = "Search school board...",
                dropupAuto = FALSE
              )
            )
          )
        ),
        shiny::conditionalPanel(
          "input.tab === 'boards'", ns = id_for,
          tags$div(
            class = "r3-controls-row mt-2",
            tags$div(
              class = "r3-ctrl r3-ctrl-bg",
              shiny::selectInput(
                id_for("a"),
                tags$span(style = paste0("color:", rel_board_a, "; font-weight:700;"), "Board A"),
                NULL, selectize = FALSE
              )
            ),
            tags$div(
              class = "r3-ctrl r3-ctrl-bg",
              shiny::selectInput(
                id_for("b"),
                tags$span(style = paste0("color:", rel_board_b, "; font-weight:700;"), "Board B"),
                NULL, selectize = FALSE
              )
            )
          )
        )
      )
    ),
    
    # The same group is carried from 3A into 3B.
    shiny::conditionalPanel(
      "input.tab !== 'time'", ns = id_for,
      box(
        tags$div(class = "r3-group-summary", shiny::uiOutput(id_for("group_label"))),
        slider("band", "Drag to filter the background range used in the charts below", c(10, 20)),
        tags$p(
          class = "r3-help mb-0",
          "The highlighted range is based on community background, not test results: it marks schools whose reported percentage falls between the handles. Other schools stay visible for comparison."
        )
      )
    ),
    
    # Figure 3A
    shiny::conditionalPanel(
      "input.tab === 'explore'", ns = id_for,
      box(
        tags$h3("What does this relationship look like across Ontario?"),
        answer("ontario_answer"),
        tags$div(class = "r3-slope-sub", shiny::uiOutput(id_for("benchmark"))),
        tags$div(
          class = "r3-plot-toolbar",
          tags$div(
            class = "r3-plot-legend",
            tags$span(
              class = "r3-legend-item",
              tags$span(class = "r3-swatch-dot r3-swatch-all", `aria-hidden` = "true"),
              "All schools (1 dot = 1 school)"
            ),
            tags$span(
              class = "r3-legend-item",
              tags$span(class = "r3-swatch-dot r3-swatch-range", `aria-hidden` = "true"),
              "Selected range"
            ),
            tags$span(
              class = "r3-legend-item",
              tags$span(class = "r3-swatch-line r3-swatch-overall", `aria-hidden` = "true"),
              "Overall trend"
            ),
            tags$span(
              class = "r3-legend-item",
              tags$span(class = "r3-swatch-line r3-swatch-highlight", `aria-hidden` = "true"),
              "Highlighted trend"
            )
          ),
          shiny::checkboxInput(
            id_for("trend"), "Show highlighted trend", TRUE, width = "auto"
          )
        ),
        tags$div(
          class = "r3-plot-wrap",
          shiny::plotOutput(
            id_for("ontario_plot"), height = "420px",
            click = shiny::clickOpts(id_for("ontario_click")),
            hover = shiny::hoverOpts(
              id_for("ontario_hover"),
              delay = 60, delayType = "throttle", nullOutside = TRUE
            )
          ),
          shiny::uiOutput(id_for("ontario_tooltip"))
        ),

        tags$p(
          class = "atlas-footnote mt-1 mb-2",
          "Tip: Click a dot to highlight a school, then hover over it to see which school it is."
        ),
        shiny::actionButton(id_for("go_boards"), shiny::HTML("Next: Compare this group across boards &rarr;"), class = "atlas-btn-primary")
      )
    ),
    
    # Figure 3B
    shiny::conditionalPanel(
      "input.tab === 'boards'", ns = id_for,
      box(
        tags$h3("How do the two boards' student backgrounds compare?"),
        tags$p(
          class = "r3-help mb-2",
          "Using only the schools inside your background range above, compare Board A and Board B across four student background measures."
        ),
        
        answer("board_indicator_answer"),
        shiny::uiOutput(id_for("board_indicator_key")),
        shiny::plotOutput(id_for("board_indicator_plot"), height = "320px")
      ),
      
      box(
        tags$h3("Does the achievement pattern differ between these boards?"),
        tags$p(
          class = "r3-help mb-2",
          "Each chart shows all schools in that board; coloured dots are the schools inside your background range above."
        ),
        answer("board_answer"),
        tags$div(
          class = "r3-plot-toolbar",
          shiny::uiOutput(id_for("board_scatter_key")),
          tags$div(
            class = "r3-ctrl r3-ctrl-bg",
            style = "max-width: 320px;",
            pick("axis", "Horizontal axis", rel_bg)
          )
        ),

        shiny::uiOutput(id_for("board_axis_note")),

        shiny::fluidRow(
          shiny::column(
            6,
            tags$div(
              class = "r3-plot-wrap",
              shiny::plotOutput(
                id_for("plot_a"), height = "340px",
                click = shiny::clickOpts(id_for("plot_a_click")),
                hover = shiny::hoverOpts(
                  id_for("plot_a_hover"),
                  delay = 60, delayType = "throttle", nullOutside = TRUE
                )
              ),
              shiny::uiOutput(id_for("plot_a_tooltip"))
            )
          ),
          shiny::column(
            6,
            tags$div(
              class = "r3-plot-wrap",
              shiny::plotOutput(
                id_for("plot_b"), height = "340px",
                click = shiny::clickOpts(id_for("plot_b_click")),
                hover = shiny::hoverOpts(
                  id_for("plot_b_hover"),
                  delay = 60, delayType = "throttle", nullOutside = TRUE
                )
              ),
              shiny::uiOutput(id_for("plot_b_tooltip"))
            )
          )
        ),
        
        tags$p(
          class = "atlas-footnote mt-1 mb-2",
          "Tip: Click a dot to highlight a school, then hover over it to see which school it is. Both boards share the same axes."
        ),
        shiny::actionButton(id_for("go_time"), shiny::HTML("Next: Track gaps over time &rarr;"), class = "atlas-btn-primary")
      )
    ),
    
    # Time comparison
    shiny::conditionalPanel(
      "input.tab === 'time'", ns = id_for,
      box(
        tags$div(class = "r3-group-summary", shiny::uiOutput(id_for("time_rule"))),
        tags$div(
          id = id_for("cuts_wrap"),
          class = "r3-outer-slider",
          htmltools::tagQuery(
            slider("cuts", "Drag handles to set the lower-group (left) and higher-group (right) cutoffs - middle range is excluded", c(5, 20))
          )$find("input.js-range-slider")$addAttrs("data-min-interval" = "1")$allTags()
        ),
        tags$p(
          class = "r3-help mb-0",
          "Schools between the lower and higher cutoffs are left out. The gap is the higher-share group's median achievement minus the lower-share group's; a negative gap means the higher-share group has a lower median result."
        ),
        tags$script(HTML(sprintf(
          "(function() {
             var wrapId = '%s';
             function syncOuterSlider() {
               var wrap = document.getElementById(wrapId);
               if (!wrap) return;
               var bar = wrap.querySelector('.irs-bar');
               var line = wrap.querySelector('.irs-line');
               if (!bar || !line) return;
               var left = parseFloat(bar.style.left) || 0;
               var width = parseFloat(bar.style.width) || 0;
               var right = Math.min(100, left + width);
               line.style.background = 'linear-gradient(to right, #0072B2 0%%, #0072B2 ' +
                 left + '%%, #E2E8E4 ' + left + '%%, #E2E8E4 ' + right +
                 '%%, #E69F00 ' + right + '%%, #E69F00 100%%)';
             }
             function enforceMinGap(wrap) {
               var inp = wrap.querySelector('input.js-range-slider');
               var irs = inp && $(inp).data('ionRangeSlider');
               if (irs && irs.options.min_interval !== 1) {
                 irs.update({ min_interval: 1 });
               }
             }
             var obs = new MutationObserver(syncOuterSlider);
             function attach() {
               var wrap = document.getElementById(wrapId);
               if (!wrap) return;
               enforceMinGap(wrap);
               obs.disconnect();
               obs.observe(wrap, { subtree: true, attributes: true, attributeFilter: ['style', 'class'] });
               syncOuterSlider();
             }
             $(document).on('shiny:connected shiny:value shiny:inputchanged', attach);
             setTimeout(attach, 250);
           })();",
          id_for("cuts_wrap")
        )))
      ),
      box(
        tags$h3("Has the achievement gap between lower- and higher-share schools changed over time?"),
        tags$p(
          class = "r3-help mb-2",
          "Top: each group's median result. Middle: subtracted gap (higher minus lower). Bottom: number of reporting schools in each group."
        ),
        answer("time_answer"),
        shiny::uiOutput(id_for("time_legend")),
        shiny::plotOutput(id_for("timeline"), height = "640px"),
        shiny::uiOutput(id_for("time_source_note"))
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
    scope_label_text <- function(scope, all_label = "All Ontario") {
      if (is.null(scope) || !length(scope) || "ALL" %in% as.character(scope) ||
          length(unique(scope)) >= length(boards)) {
        return(all_label)
      }
      picked <- board_name(scope)
      picked <- picked[!is.na(picked)]
      if (!length(picked)) return(all_label)
      if (length(picked) <= 2L) return(paste(picked, collapse = ", "))
      paste0(paste(picked[1:2], collapse = ", "), " + ", length(picked) - 2L, " more")
    }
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
      set_choices("year", rev(years), rel_pick(app_state$year, years, tail(years, 1)))
      shinyWidgets::updatePickerInput(
        session, "region",
        choices = boards,
        selected = character(0)
      )
      init_scope <- if (!is.null(ctx$scope) && !identical(ctx$scope, "ALL")) {
        intersect(as.character(ctx$scope), unname(boards))
      } else {
        character(0)
      }
      shinyWidgets::updatePickerInput(
        session, "scope",
        choices = boards,
        selected = init_scope
      )
    }, once = TRUE)

    shiny::observeEvent(app_state$rel_context$board_a, {
      a <- rel_pick(app_state$rel_context$board_a, boards, NULL)
      if (is.null(a) || identical(a, input$a)) return()
      shiny::updateSelectInput(session, "a", selected = a)
      if (identical(a, input$b)) {
        others <- setdiff(unname(boards), a)
        if (length(others)) {
          shiny::updateSelectInput(session, "b", selected = others[1])
        }
      }
    }, ignoreInit = TRUE)
    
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
      shiny::updateSelectInput(session, "axis", selected = input$bg)
    })
    
    shiny::observeEvent(input$go_boards, {
      shiny::updateSelectInput(session, "axis", selected = input$bg)
      shiny::updateTabsetPanel(session, "tab", selected = "boards")
    })

    shiny::observeEvent(input$go_time, {
      shiny::updateTabsetPanel(session, "tab", selected = "time")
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
    
    output$group_label <- shiny::renderUI({
      shiny::req(input$bg, input$band)
      range_text <- sprintf("%s: %g-%g%%", rel_name(input$bg), input$band[1], input$band[2])
      z <- cohort()

      if (identical(input$tab, "boards") && !is.null(input$a) && !is.null(input$b)) {
        n_a_all <- sum(z$board_number %in% input$a, na.rm = TRUE)
        n_a_sel <- sum(z$board_number %in% input$a & z$selected, na.rm = TRUE)
        n_b_all <- sum(z$board_number %in% input$b, na.rm = TRUE)
        n_b_sel <- sum(z$board_number %in% input$b & z$selected, na.rm = TRUE)
        return(shiny::tags$div(
          shiny::tags$strong("Matching schools in range "),
          shiny::tags$span(paste0("(", range_text, "): ")),
          shiny::tags$strong(style = paste0("color:", rel_board_a, ";"),
                             sprintf("%s: %s of %s", board_name(input$a),
                                     format(n_a_sel, big.mark = ","), format(n_a_all, big.mark = ","))),
          " | ",
          shiny::tags$strong(style = paste0("color:", rel_board_b, ";"),
                             sprintf("%s: %s of %s", board_name(input$b),
                                     format(n_b_sel, big.mark = ","), format(n_b_all, big.mark = ",")))
        ))
      }

      n_all <- nrow(z)
      n_sel <- sum(z$selected, na.rm = TRUE)
      shiny::tags$div(
        shiny::tags$strong("Highlighted range: "),
        range_text,
        shiny::tags$span(
          class = "text-muted",
          sprintf(" - %s of %s schools match",
                  format(n_sel, big.mark = ","), format(n_all, big.mark = ","))
        )
      )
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
    shiny::observe({
      shiny::req(input$bg)
      z <- assessed()
      if (identical(input$tab, "boards") && !is.null(input$a) && !is.null(input$b)) {
        va <- z[[input$bg]][z$board_number %in% input$a]
        vb <- z[[input$bg]][z$board_number %in% input$b]
        va <- sort(va[is.finite(va)])
        vb <- sort(vb[is.finite(vb)])
        if (!length(va) || !length(vb)) return()

        # Stop the slider at the shared range where both boards still have at
        # least 5 schools (falling back to the shared min/max if a board is tiny).
        low_a <- if (length(va) >= 5L) va[1] else va[1]
        low_b <- if (length(vb) >= 5L) vb[1] else vb[1]
        high_a <- if (length(va) >= 5L) va[length(va) - 4L] else max(va)
        high_b <- if (length(vb) >= 5L) vb[length(vb) - 4L] else max(vb)

        xmin <- max(0, floor(max(low_a, low_b)))
        xmax <- min(100, ceiling(min(high_a, high_b)))
        if (xmax <= xmin) {
          both <- c(va, vb)
          xmin <- max(0, floor(min(both)))
          xmax <- min(100, ceiling(max(both)))
        }
      } else {
        vals <- z[[input$bg]]
        vals <- vals[is.finite(vals)]
        if (!length(vals)) return()
        xmin <- max(0, floor(min(vals)))
        xmax <- min(100, ceiling(max(vals)))
      }
      if (xmax <= xmin) xmax <- min(100, xmin + 1)

      cur <- shiny::isolate(input$band)
      if (is.null(cur) || length(cur) != 2L) cur <- c(10, 20)
      lo <- max(xmin, min(cur[1], xmax))
      hi <- max(lo, min(cur[2], xmax))
      shiny::updateSliderInput(session, "band", min = xmin, max = xmax, value = c(lo, hi))
    })

    cohort <- shiny::reactive({
      shiny::req(input$bg, input$band)
      z <- assessed()
      x <- z[[input$bg]]
      valid <- is.finite(x)
      selected <- valid & x >= input$band[1] & x <= input$band[2]
      
      z$selected <- selected
      z[which(valid), , drop = FALSE]
    })
    
    
    # ---------------------- Figure 3A: Ontario ----------------------
    
    fmt_slope_pp <- function(slope) {
      if (!is.finite(slope)) return("no trend")
      if (abs(slope) < 0.005) return("0.00 pp")
      sprintf("%+.2f pp", slope)
    }

    slope_badge <- function(slope, text = fmt_slope_pp(slope)) {
      cls <- if (!is.finite(slope) || abs(slope) < 0.005) {
        "r3-slope-badge r3-slope-neutral"
      } else if (slope > 0) {
        "r3-slope-badge r3-slope-pos"
      } else {
        "r3-slope-badge r3-slope-neg"
      }
      shiny::tags$span(class = cls, text)
    }

    output$ontario_answer <- shiny::renderUI({
      z <- cohort()
      n_all <- nrow(z)
      if (n_all < 5L) {
        return(shiny::span(sprintf(
          "%d reporting schools in this scope. Broaden the scope to estimate a trend.", n_all
        )))
      }

      fit_all <- rel_fit_line(z, input$bg, "result")
      if (is.null(fit_all)) {
        return(shiny::span(sprintf(
          "%s reporting schools - not enough variation in %s to fit a trend line.",
          format(n_all, big.mark = ","), rel_name(input$bg)
        )))
      }

      s_all <- unname(stats::coef(fit_all)[["x"]])
      shiny::span(
        paste0("Overall trend (", format(n_all, big.mark = ","), " schools): each "),
        bold("+1 pp"), " in ", bold(rel_name(input$bg)), " is associated with ",
        slope_badge(s_all),
        " in ", bold(test_name()),
        " (or ",
        slope_badge(s_all, sprintf("%+.1f pp per +10 pp", s_all * 10)),
        ")."
      )
    })

    output$benchmark <- shiny::renderUI({
      z <- cohort()
      n_sel <- sum(z$selected, na.rm = TRUE)
      if (n_sel < 5L) {
        return(shiny::span(
          shiny::tags$strong(
            style = paste0("color:", rel_focus, ";"),
            paste0("Highlighted range (", n_sel, if (n_sel == 1L) " school): " else " schools): ")
          ),
          shiny::tags$span(
            class = "text-muted",
            "Widen the range to fit a highlighted trend."
          )
        ))
      }

      fit_all <- rel_fit_line(z, input$bg, "result")
      fit_sel <- rel_fit_line(z, input$bg, "result", z$selected)
      if (is.null(fit_sel)) {
        return(shiny::span(
          shiny::tags$strong(
            style = paste0("color:", rel_focus, ";"),
            paste0("Highlighted range (", format(n_sel, big.mark = ","), " schools): ")
          ),
          shiny::tags$span(
            class = "text-muted",
            "Widen the slider to at least two distinct values to fit a trend line."
          )
        ))
      }

      s_sel <- unname(stats::coef(fit_sel)[["x"]])
      compare_note <- ""
      if (!is.null(fit_all)) {
        s_all <- unname(stats::coef(fit_all)[["x"]])
        delta <- s_sel - s_all
        if (abs(delta) < 0.05) {
          compare_note <- " (similar slope to overall)."
        } else if (abs(s_sel) > abs(s_all)) {
          compare_note <- sprintf(" (steeper than overall by %.2f pp per +1 pp).", abs(delta))
        } else {
          compare_note <- sprintf(" (flatter than overall by %.2f pp per +1 pp).", abs(delta))
        }
      }

      shiny::span(
        shiny::tags$strong(
          style = paste0("color:", rel_focus, ";"),
          paste0("Highlighted range (", format(n_sel, big.mark = ","), " schools): ")
        ),
        "each ", bold("+1 pp"), " is associated with ",
        slope_badge(s_sel),
        compare_note
      )
    })
    
    x_limit <- function(x) {
      x <- x[is.finite(x)]
      if (!length(x)) 100 else max(10, 10 * ceiling(max(x) / 10))
    }
    
    scatter <- function(z, key, title, colour, xmax, trend = FALSE,
                        overall_trend = TRUE, selected_id = NULL,
                        trend_colour = "#263D32",
                        ref_df = NULL, ref_colour = NULL,
                        point_shape = 21L) {
      z <- z[is.finite(z[[key]]) & is.finite(z$result), , drop = FALSE]
      if (!nrow(z)) return(rel_blank("No schools report both measures."))

      df <- data.frame(
        x = z[[key]],
        y = z$result,
        selected = !is.na(z$selected) & z$selected,
        school_number = if ("school_number" %in% names(z)) as.character(z$school_number) else NA_character_,
        stringsAsFactors = FALSE
      )

      x_ticks <- pretty(c(0, xmax), n = 5)
      x_ticks <- x_ticks[x_ticks >= 0 & x_ticks <= xmax]
      y_ticks <- seq(0, 100, 25)
      y_lab <- if (identical(input$grade, "10")) {
        "First-attempt OSSLT pass rate (%)"
      } else {
        "Students meeting the standard (%)"
      }

      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
        ggplot2::geom_point(
          data = df[!df$selected, , drop = FALSE],
          shape = 16L, size = 1.6, alpha = 0.26, colour = "#87958D",
          na.rm = TRUE
        ) +
        ggplot2::geom_point(
          data = df[df$selected, , drop = FALSE],
          shape = point_shape, size = 2.3, stroke = 0.6,
          colour = grDevices::adjustcolor(colour, alpha.f = 0.72),
          fill = grDevices::adjustcolor(colour, alpha.f = 0.42),
          na.rm = TRUE
        )

      add_fit_segment <- function(plot_obj, fit_x, fit_y, which, col, lwd, lty = "solid") {
        fit <- rel_fit_line(data.frame(x = fit_x, y = fit_y), "x", "y", which)
        if (is.null(fit)) return(plot_obj)
        xx <- range(fit_x[which])
        yy <- stats::predict(fit, newdata = data.frame(x = xx))
        seg_df <- data.frame(x = xx[1], xend = xx[2], y = yy[1], yend = yy[2])
        plot_obj +
          ggplot2::geom_segment(
            data = seg_df,
            ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$yend),
            colour = grDevices::adjustcolor("#FFFFFF", alpha.f = 0.88),
            linewidth = lwd + 1.2, linetype = "solid", inherit.aes = FALSE
          ) +
          ggplot2::geom_segment(
            data = seg_df,
            ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$yend),
            colour = col, linewidth = lwd, linetype = lty, inherit.aes = FALSE
          )
      }

      if (isTRUE(overall_trend)) {
        p <- add_fit_segment(p, df$x, df$y, rep(TRUE, nrow(df)), trend_colour, 1.15, "solid")
      }
      if (isTRUE(trend)) {
        trend_col <- if (isTRUE(overall_trend)) "#8C2D04" else trend_colour
        trend_lty <- if (isTRUE(overall_trend)) "dashed" else "solid"
        p <- add_fit_segment(p, df$x, df$y, df$selected, trend_col, 1.25, trend_lty)
      }
      if (!is.null(ref_df) && !is.null(ref_colour)) {
        rf <- ref_df[is.finite(ref_df[[key]]) & is.finite(ref_df$result), , drop = FALSE]
        if (nrow(rf) >= 5L) {
          rf_which <- if ("selected" %in% names(rf) && !isTRUE(overall_trend)) rf$selected else rep(TRUE, nrow(rf))
          p <- add_fit_segment(p, rf[[key]], rf$result, rf_which, ref_colour, 1.05, "dashed")
        }
      }

      if (!is.null(selected_id) && any(!is.na(df$school_number))) {
        hit <- df[!is.na(df$school_number) & df$school_number == as.character(selected_id), , drop = FALSE]
        if (nrow(hit) >= 1L) {
          p <- p +
            ggplot2::geom_point(
              data = hit,
              ggplot2::aes(x = .data$x, y = .data$y),
              shape = point_shape, size = 3.8, stroke = 1.6,
              colour = ATLAS_PALETTE$ink_strong, fill = "#FFFFFF",
              inherit.aes = FALSE
            )
        }
      }

      p +
        ggplot2::scale_x_continuous(breaks = x_ticks, limits = c(-1, xmax + 1), expand = c(0, 0)) +
        ggplot2::scale_y_continuous(breaks = y_ticks, limits = c(-1, 101), expand = c(0, 0)) +
        ggplot2::labs(
          title = title,
          x = paste0(rel_name(key), " (%)"),
          y = y_lab
        ) +
        theme_atlas(base_size = 11.5) +
        ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
    }

    clicked_school_id <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$ontario_click, {
      z <- cohort()
      if (!nrow(z)) {
        clicked_school_id(NULL)
        return()
      }
      z$x <- z[[input$bg]]
      z$y <- z$result
      near <- shiny::nearPoints(
        z, input$ontario_click, xvar = "x", yvar = "y",
        threshold = 8, maxpoints = 1
      )
      if (!nrow(near)) {
        clicked_school_id(NULL)
        return()
      }
      picked <- as.character(near$school_number[1])
      if (identical(picked, clicked_school_id())) {
        clicked_school_id(NULL)
      } else {
        clicked_school_id(picked)
      }
    })
    
    output$ontario_plot <- shiny::renderPlot({
      z <- cohort()
      n <- nrow(z)
      scope_label <- scope_label_text(input$scope, "All Ontario")
      scatter(z, input$bg,
              paste0(test_name(), " | ", scope_label, " | ", rel_year_short_ascii(input$year),
                     " (", format(n, big.mark = ","), " schools)"),
              rel_focus, x_limit(z[[input$bg]]), isTRUE(input$trend),
              selected_id = clicked_school_id())
    }, res = 96, alt = paste(
      "Scatterplot of Ontario elementary schools, with background percentage on the",
      "horizontal axis and the percent meeting the selected provincial standard on",
      "the vertical axis. Each point is one school; highlighted points match the",
      "selected background range."
    ))
    
    output$ontario_tooltip <- shiny::renderUI({
      sel_id <- clicked_school_id()
      h <- input$ontario_hover
      if (is.null(sel_id) || is.null(h)) return(NULL)
      z <- cohort()
      if (!nrow(z) || !"school_number" %in% names(z)) return(NULL)
      
      sel <- z[as.character(z$school_number) == as.character(sel_id), , drop = FALSE]
      if (!nrow(sel)) return(NULL)
      sel$x <- sel[[input$bg]]
      sel$y <- sel$result
      near <- shiny::nearPoints(
        sel, h, xvar = "x", yvar = "y", threshold = 12, maxpoints = 1
      )
      if (!nrow(near)) return(NULL)
      
      left_px <- h$coords_css$x
      top_px <- h$coords_css$y
      if (is.null(left_px) || is.null(top_px)) return(NULL)
      
      near_right <- !is.null(h$range$right) && !is.null(h$coords_img$x) &&
        (h$coords_img$x > (h$range$left + (h$range$right - h$range$left) * 0.62))
      transform_css <- if (isTRUE(near_right)) "translate(calc(-100% - 12px), -50%)" else "translate(12px, -50%)"
      
      shiny::tags$div(
        class = "r3-hover-tooltip",
        style = sprintf("left: %.0fpx; top: %.0fpx; transform: %s;", left_px, top_px, transform_css),
        shiny::tags$strong(near$school_name[1]),
        shiny::tags$div(class = "r3-hover-tooltip-meta", near$board_name[1]),
        shiny::tags$div(
          sprintf("%s: %.1f%% | %s: %.1f%%",
                  rel_name(input$bg), near$x[1],
                  test_name(), near$y[1])
        )
      )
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
        a_ok <- any(is.finite(s$A))
        b_ok <- any(is.finite(s$B))
        n_a <- max(s$nA, 0L, na.rm = TRUE)
        n_b <- max(s$nB, 0L, na.rm = TRUE)
        if (!a_ok && !b_ok) {
          return(shiny::span(
            shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), board_name(ids[1])),
            sprintf(" (%d) and ", n_a),
            shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), board_name(ids[2])),
            sprintf(" (%d) both have fewer than 5 matching schools in this range, so board medians are hidden. Widen the slider range to compare them.", n_b)
          ))
        } else if (!a_ok) {
          return(shiny::span(
            shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), board_name(ids[1])),
            sprintf(" has fewer than 5 matching schools in this range (%d), so its medians are hidden. Widen the slider range to compare both boards.", n_a)
          ))
        } else {
          return(shiny::span(
            shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), board_name(ids[2])),
            sprintf(" has fewer than 5 matching schools in this range (%d), so its medians are hidden. Widen the slider range to compare both boards.", n_b)
          ))
        }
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
        "Largest difference: ", shiny::tags$strong(rel_name(s$key[i]), .noWS = "after"), ". ",
        shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), board_name(ids[1])),
        ": ", bold(rel_pct(s$A[i])), "; ",
        shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), board_name(ids[2])),
        ": ", shiny::tags$strong(rel_pct(s$B[i]), .noWS = "after"), "."
      )
    })

    output$board_indicator_key <- shiny::renderUI({
      ids <- pair()
      if (ids[1] == ids[2]) return(NULL)
      shiny::tags$div(
        class = "r3-plot-legend mb-2",
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:10px; height:10px; border-radius:50%; background:", rel_board_a, ";")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), paste0("A: ", board_name(ids[1])))
        ),
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:9px; height:9px; transform:rotate(45deg); background:", rel_board_b, "; margin-right:2px;")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), paste0("B: ", board_name(ids[2])))
        )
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
      same_pt <- is.finite(s$A) & is.finite(s$B) & abs(s$A - s$B) < 0.05
      s$ay <- s$y + ifelse(same_pt, 0.11, 0)
      s$by <- s$y - ifelse(same_pt, 0.11, 0)
      s$label_wrapped <- stringr::str_wrap(s$indicator, width = 30)

      xmax <- x_limit(c(s$A, s$B))
      x_ticks <- pretty(c(0, xmax), n = 5)
      x_ticks <- x_ticks[x_ticks >= 0 & x_ticks <= xmax]
      col_a_x <- xmax * 1.15
      col_b_x <- xmax * 1.33
      xmax_plot <- xmax * 1.37
      header_y <- nrow(s) + 0.48
      seg_df <- s[is.finite(s$A) & is.finite(s$B), , drop = FALSE]

      ggplot2::ggplot(s) +
        ggplot2::geom_segment(
          data = seg_df,
          ggplot2::aes(x = .data$A, xend = .data$B, y = .data$y, yend = .data$y),
          colour = ATLAS_PALETTE$border, linewidth = 1.2, na.rm = TRUE
        ) +
        ggplot2::geom_point(
          ggplot2::aes(x = .data$A, y = .data$ay),
          colour = rel_board_a, shape = ATLAS_SHAPES$a_solid, size = 4, na.rm = TRUE
        ) +
        ggplot2::geom_point(
          ggplot2::aes(x = .data$B, y = .data$by),
          colour = rel_board_b, shape = ATLAS_SHAPES$b_solid, size = 4.5, na.rm = TRUE
        ) +
        ggplot2::annotate(
          "text", x = col_a_x, y = header_y, label = "A median",
          colour = rel_board_a, fontface = "bold", size = 3.4, hjust = 1
        ) +
        ggplot2::annotate(
          "text", x = col_b_x, y = header_y, label = "B median",
          colour = rel_board_b, fontface = "bold", size = 3.4, hjust = 1
        ) +
        ggplot2::geom_text(
          ggplot2::aes(x = col_a_x, y = .data$y, label = rel_pct(.data$A)),
          colour = ifelse(is.finite(s$A), rel_board_a, ATLAS_PALETTE$ink_muted),
          fontface = ifelse(is.finite(s$A), "bold", "plain"),
          size = 3.4, hjust = 1
        ) +
        ggplot2::geom_text(
          ggplot2::aes(x = col_b_x, y = .data$y, label = rel_pct(.data$B)),
          colour = ifelse(is.finite(s$B), rel_board_b, ATLAS_PALETTE$ink_muted),
          fontface = ifelse(is.finite(s$B), "bold", "plain"),
          size = 3.4, hjust = 1
        ) +
        ggplot2::scale_y_continuous(
          breaks = s$y,
          labels = s$label_wrapped,
          limits = c(0.5, nrow(s) + 0.65)
        ) +
        ggplot2::scale_x_continuous(
          breaks = x_ticks,
          labels = paste0(x_ticks, "%"),
          limits = c(-xmax * 0.02, xmax_plot),
          expand = c(0, 0)
        ) +
        ggplot2::labs(x = "Median school percentage (%)", y = NULL) +
        theme_atlas(base_size = 11.5) +
        ggplot2::theme(panel.grid.major.y = ggplot2::element_line(colour = "#EFF3F0", linewidth = 0.4))
    }, res = 96, alt = paste(
      "Aligned dot plot comparing two school board medians across student background",
      "measures on a shared percentage scale, with exact A and B medians aligned on the right."
    ))
    
    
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
      shiny::req(input$axis)

      z <- board_rows()
      k <- input$axis
      one_a <- z[z$board_number %in% ids[1], , drop = FALSE]
      one_b <- z[z$board_number %in% ids[2], , drop = FALSE]

      fit_a <- rel_fit_line(one_a, k, "result", one_a$selected)
      fit_b <- rel_fit_line(one_b, k, "result", one_b$selected)

      if (is.null(fit_a) && is.null(fit_b)) {
        return(shiny::span("Neither board has enough schools in your selected range to fit a trend line. Widen the slider range."))
      }
      if (is.null(fit_a)) {
        return(shiny::span(
          shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), board_name(ids[1])),
          " does not have enough schools in your selected range to fit a trend line. Widen the slider range."
        ))
      }
      if (is.null(fit_b)) {
        return(shiny::span(
          shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), board_name(ids[2])),
          " does not have enough schools in your selected range to fit a trend line. Widen the slider range."
        ))
      }

      sa <- unname(stats::coef(fit_a)[["x"]])
      sb <- unname(stats::coef(fit_b)[["x"]])
      diff_abs <- abs(sa) - abs(sb)
      compare_note <- if (abs(diff_abs) < 0.05) {
        " (similar slopes)."
      } else if (diff_abs > 0) {
        sprintf(" (%s is steeper by %.2f pp per +1 pp).", board_name(ids[1]), abs(diff_abs))
      } else {
        sprintf(" (%s is steeper by %.2f pp per +1 pp).", board_name(ids[2]), abs(diff_abs))
      }

      shiny::span(
        "Per ", bold("+1 pp"), " in ", bold(rel_name(k)), " ", shiny::HTML("&rarr;"), " ", bold(test_name()), ": ",
        shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), board_name(ids[1])),
        " ", slope_badge(sa),
        " | ",
        shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), board_name(ids[2])),
        " ", slope_badge(sb),
        compare_note
      )
    })

    output$board_axis_note <- shiny::renderUI({
      shiny::req(input$bg, input$axis, input$band)
      if (identical(input$axis, input$bg)) return(NULL)
      shiny::tags$p(
        class = "atlas-footnote mb-2",
        sprintf(
          "Note: Coloured dots and trend lines still represent schools inside your top '%s' range (%g-%g%%), plotted against '%s' below.",
          rel_name(input$bg), input$band[1], input$band[2], rel_name(input$axis)
        )
      )
    })

    output$board_scatter_key <- shiny::renderUI({
      ids <- pair()
      if (ids[1] == ids[2]) return(NULL)
      shiny::tags$div(
        class = "r3-plot-legend",
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(class = "r3-swatch-dot r3-swatch-all", `aria-hidden` = "true"),
          "Other schools"
        ),
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:9px; height:9px; border-radius:50%; background:", rel_board_a, ";")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), paste0(board_name(ids[1]), " (selected range)"))
        ),
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:8px; height:8px; transform:rotate(45deg); background:", rel_board_b, "; margin-right:2px;")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), paste0(board_name(ids[2]), " (selected range)"))
        ),
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:18px; height:0; border-top:2.5px solid ", rel_board_a, ";")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), paste0(board_name(ids[1]), " trend"))
        ),
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:18px; height:0; border-top:2.5px solid ", rel_board_b, ";")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), paste0(board_name(ids[2]), " trend"))
        ),
        shiny::tags$span(class = "text-muted small", "(dashed = other board for reference)")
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
    
    clicked_board_a_id <- shiny::reactiveVal(NULL)
    clicked_board_b_id <- shiny::reactiveVal(NULL)

    handle_board_click <- function(click, board_id, state_val) {
      z <- board_rows()
      one <- z[z$board_number %in% board_id, , drop = FALSE]
      if (!nrow(one)) {
        state_val(NULL)
        return()
      }
      one$x <- one[[input$axis]]
      one$y <- one$result
      near <- shiny::nearPoints(
        one, click, xvar = "x", yvar = "y",
        threshold = 8, maxpoints = 1
      )
      if (!nrow(near)) {
        state_val(NULL)
        return()
      }
      picked <- as.character(near$school_number[1])
      if (identical(picked, state_val())) state_val(NULL) else state_val(picked)
    }

    shiny::observeEvent(input$plot_a_click, {
      handle_board_click(input$plot_a_click, input$a, clicked_board_a_id)
    })
    shiny::observeEvent(input$plot_b_click, {
      handle_board_click(input$plot_b_click, input$b, clicked_board_b_id)
    })

    draw_board <- function(id, colour, other_id, other_colour, selected_id = NULL, point_shape = 21L) {
      ids <- pair()
      if (ids[1] == ids[2]) return(rel_blank("Choose two different boards."))
      shiny::req(input$axis)
      z <- board_rows()
      k <- input$axis
      one <- z[z$board_number %in% id, , drop = FALSE]
      other <- z[z$board_number %in% other_id, , drop = FALSE]
      
      scatter(one, k,
              paste0(board_name(id), " (", format(nrow(one), big.mark = ","),
                     " schools)"),
              colour, x_limit(z[[k]]), trend = TRUE, overall_trend = FALSE,
              selected_id = selected_id,
              trend_colour = colour,
              ref_df = other, ref_colour = other_colour,
              point_shape = point_shape)
    }
    
    output$plot_a <- shiny::renderPlot(
      draw_board(input$a, rel_board_a, input$b, rel_board_b, clicked_board_a_id(), point_shape = 21L), res = 96,
      alt = paste(
        "Scatterplot of schools in Board A, with the selected background measure on",
        "the horizontal axis and achievement percentage on the vertical axis. Each",
        "point is one school; solid blue line shows Board A's trend and dashed orange",
        "line shows Board B's trend for direct comparison."
      )
    )
    output$plot_b <- shiny::renderPlot(
      draw_board(input$b, rel_board_b, input$a, rel_board_a, clicked_board_b_id(), point_shape = 23L), res = 96,
      alt = paste(
        "Scatterplot of schools in Board B, with the selected background measure on",
        "the horizontal axis and achievement percentage on the vertical axis. Each",
        "point is one school; solid orange line shows Board B's trend and dashed blue",
        "line shows Board A's trend for direct comparison."
      )
    )

    board_tooltip_ui <- function(h, board_id, sel_id) {
      if (is.null(sel_id) || is.null(h)) return(NULL)
      z <- board_rows()
      sel <- z[z$board_number %in% board_id & as.character(z$school_number) == as.character(sel_id), , drop = FALSE]
      if (!nrow(sel)) return(NULL)
      sel$x <- sel[[input$axis]]
      sel$y <- sel$result
      near <- shiny::nearPoints(sel, h, xvar = "x", yvar = "y",
                                threshold = 12, maxpoints = 1)
      if (!nrow(near)) return(NULL)
      left_px <- h$coords_css$x
      top_px <- h$coords_css$y
      if (is.null(left_px) || is.null(top_px)) return(NULL)
      near_right <- !is.null(h$range$right) && !is.null(h$coords_img$x) &&
        (h$coords_img$x > (h$range$left + (h$range$right - h$range$left) * 0.55))
      transform_css <- if (isTRUE(near_right)) "translate(calc(-100% - 12px), -50%)" else "translate(12px, -50%)"
      shiny::tags$div(
        class = "r3-hover-tooltip",
        style = sprintf("left: %.0fpx; top: %.0fpx; transform: %s;", left_px, top_px, transform_css),
        shiny::tags$strong(near$school_name[1]),
        shiny::tags$div(class = "r3-hover-tooltip-meta", near$board_name[1]),
        shiny::tags$div(
          sprintf("%s: %.1f%% | %s: %.1f%%",
                  rel_name(input$axis), near$x[1], test_name(), near$y[1])
        )
      )
    }

    output$plot_a_tooltip <- shiny::renderUI({
      board_tooltip_ui(input$plot_a_hover, input$a, clicked_board_a_id())
    })
    output$plot_b_tooltip <- shiny::renderUI({
      board_tooltip_ui(input$plot_b_hover, input$b, clicked_board_b_id())
    })
    
    
    # ---------------------- Gaps over time ----------------------

    shiny::observe({
      shiny::req(input$tab == "time", input$bg, input$test)
      z <- rel_filter_scope(d, input$region)
      non_covid <- setdiff(years, c("2019-2020", "2020-2021"))

      yr_bounds <- lapply(non_covid, function(yr) {
        s <- z[z$year %in% yr, , drop = FALSE]
        x <- s[[input$bg]]
        y <- s[[input$test]]
        v <- sort(x[is.finite(x) & is.finite(y)])
        if (length(v) < 10L) return(NULL)
        c(lo = v[5L], hi = v[length(v) - 4L])
      })
      yr_bounds <- Filter(Negate(is.null), yr_bounds)

      if (length(yr_bounds) > 0L) {
        lo_vals <- vapply(yr_bounds, `[[`, numeric(1), "lo")
        hi_vals <- vapply(yr_bounds, `[[`, numeric(1), "hi")
        xmin <- max(0, ceiling(max(lo_vals)))
        xmax <- min(100, floor(min(hi_vals)))
        if (xmax <= xmin) {
          # Fall back to the latest valid year's 5-school bounds
          last_b <- tail(yr_bounds, 1)[[1]]
          xmin <- max(0, ceiling(last_b[["lo"]]))
          xmax <- min(100, floor(last_b[["hi"]]))
        }
      } else {
        vals <- z[[input$bg]]
        vals <- vals[is.finite(vals)]
        if (!length(vals)) return()
        xmin <- max(0, floor(min(vals)))
        xmax <- min(100, ceiling(max(vals)))
      }
      if (xmax <= xmin) xmax <- min(100, xmin + 1)

      cur <- shiny::isolate(input$cuts)
      if (is.null(cur) || length(cur) != 2L) cur <- c(5, 20)
      lo <- max(xmin, min(cur[1], xmax - 1))
      hi <- max(lo + 1, min(cur[2], xmax))
      if (hi > xmax) {
        hi <- xmax
        lo <- max(xmin, xmax - 1)
      }
      shiny::updateSliderInput(session, "cuts", min = xmin, max = xmax, value = c(lo, hi))
    })
    
    output$time_rule <- shiny::renderUI({
      shiny::req(input$cuts, input$bg)
      s <- gaps()
      latest <- tail(s[is.finite(s$Gap), , drop = FALSE], 1)
      count_note <- if (nrow(latest) == 1L) {
        sprintf(" - in %s: %s lower vs %s higher schools",
                rel_year_short_ascii(latest$Year),
                format(latest$Lower_n, big.mark = ","),
                format(latest$Higher_n, big.mark = ","))
      } else {
        ""
      }
      shiny::tags$div(
        shiny::tags$strong(paste0(rel_name(input$bg), ": ")),
        shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), sprintf("lower group <= %g%%", input$cuts[1])),
        " vs ",
        shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), sprintf("higher group >= %g%%", input$cuts[2])),
        shiny::tags$span(class = "text-muted", count_note)
      )
    })
    
    gaps <- shiny::reactive({
      test_name()
      shiny::req(input$bg, input$cuts)
      
      z <- rel_filter_scope(d, input$region)
      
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
        return(shiny::span("Separate the two cutoffs to compare distinct lower and higher groups."))
      }
      
      s <- gaps()
      s <- s[is.finite(s$Gap), , drop = FALSE]
      if (!nrow(s)) return(shiny::span("No year has at least 5 reporting schools in both groups. Adjust the cutoffs."))
      
      v <- tail(s, 1)
      first_v <- head(s, 1)
      if (abs(v$Gap) < .05) {
        return(shiny::span(
          bold(rel_year_short_ascii(v$Year)), ": ", bold(test_name()),
          " medians matched between the two groups (0.0 pp gap)."
        ))
      }
      
      earlier_note <- if (nrow(s) >= 2L && !identical(first_v$Year, v$Year)) {
        sprintf(" (compared with %+.1f pp in %s).", first_v$Gap, rel_year_short_ascii(first_v$Year))
      } else {
        "."
      }

      shiny::span(
        "In ", shiny::tags$strong(rel_year_short_ascii(v$Year), .noWS = "after"),
        ", for ", shiny::tags$strong(test_name(), .noWS = "after"),
        ", the higher ", bold(rel_name(input$bg)), " group differed by ",
        slope_badge(v$Gap, sprintf("%+.1f pp", v$Gap)),
        " vs the lower group",
        earlier_note
      )
    })

    output$time_legend <- shiny::renderUI({
      shiny::req(input$cuts)
      shiny::tags$div(
        class = "r3-plot-legend mb-2",
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:10px; height:10px; border-radius:50%; background:", rel_board_a, ";")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_a, ";"), sprintf("Lower group (<= %g%%)", input$cuts[1]))
        ),
        shiny::tags$span(
          class = "r3-legend-item",
          shiny::tags$span(
            `aria-hidden` = "true",
            style = paste0("display:inline-block; width:9px; height:9px; transform:rotate(45deg); background:", rel_board_b, "; margin-right:2px;")
          ),
          shiny::tags$strong(style = paste0("color:", rel_board_b, ";"), sprintf("Higher group (>= %g%%)", input$cuts[2]))
        )
      )
    })
    
    output$timeline <- shiny::renderPlot({
      s <- gaps()
      ok <- is.finite(s$Gap)
      if (!any(ok)) return(rel_blank("No comparable results for these cutoffs."))

      s$x <- seq_len(nrow(s))
      scope_label <- scope_label_text(input$region, "All Ontario")
      lower_col <- rel_board_a
      higher_col <- rel_board_b
      covid_spots <- which(s$Year %in% c("2019-2020", "2020-2021"))
      brk <- if (identical(input$bg, "pct_low_income")) match("2022-2023", s$Year) else NA_integer_

      starts <- c(TRUE, !head(ok, -1)) |
        (input$bg == "pct_low_income" & s$Year == "2022-2023")
      s$seg <- cumsum(starts)
      s_ok <- s[ok, , drop = FALSE]

      x_limits <- c(0.55, nrow(s) + 0.45)
      x_labels <- rel_year_short_ascii(s$Year)

      add_context_layers <- function(p, ymin, ymax, show_labels = FALSE) {
        if (length(covid_spots) == 2L) {
          p <- p +
            ggplot2::annotate(
              "rect",
              xmin = covid_spots[1] - 0.35, xmax = covid_spots[2] + 0.35,
              ymin = ymin, ymax = ymax,
              fill = "#DCE5DF", alpha = 0.35
            )
          if (isTRUE(show_labels)) {
            p <- p +
              ggplot2::annotate(
                "text", x = mean(covid_spots), y = 7, label = "no new test*",
                colour = ATLAS_PALETTE$ink_muted, size = 3.1
              )
          }
        }
        if (!is.na(brk) && brk > 1L) {
          p <- p +
            ggplot2::geom_vline(
              xintercept = brk - 0.5,
              colour = "#86958C", linetype = "dotted", linewidth = 0.75
            )
          if (isTRUE(show_labels)) {
            p <- p +
              ggplot2::annotate(
                "text", x = brk - 0.42, y = 99, label = "source change**",
                hjust = 0, vjust = 0.5, colour = ATLAS_PALETTE$ink_muted, size = 3.0
              )
          }
        }
        p
      }

      # --- Panel 1: Each group's median over time (0-100%) ---
      lo_above <- s_ok$Lower >= s_ok$Higher
      s_ok$lo_vjust <- ifelse(lo_above, -0.8, 1.8)
      s_ok$hi_vjust <- ifelse(lo_above, 1.8, -0.8)

      p1 <- ggplot2::ggplot(s_ok, ggplot2::aes(x = .data$x))
      p1 <- add_context_layers(p1, 0, 108, show_labels = TRUE)
      p1 <- p1 +
        ggplot2::geom_line(
          ggplot2::aes(y = .data$Lower, group = .data$seg),
          colour = lower_col, linewidth = 1.15
        ) +
        ggplot2::geom_line(
          ggplot2::aes(y = .data$Higher, group = .data$seg),
          colour = higher_col, linewidth = 1.15
        ) +
        ggplot2::geom_point(
          ggplot2::aes(y = .data$Lower),
          shape = 21L, fill = lower_col, colour = "#FFFFFF", stroke = 0.9, size = 3.2
        ) +
        ggplot2::geom_point(
          ggplot2::aes(y = .data$Higher),
          shape = 23L, fill = higher_col, colour = "#FFFFFF", stroke = 0.9, size = 3.2
        ) +
        ggplot2::geom_text(
          ggplot2::aes(y = .data$Lower, label = sprintf("%.0f%%", .data$Lower), vjust = .data$lo_vjust),
          colour = lower_col, fontface = "bold", size = 3.1
        ) +
        ggplot2::geom_text(
          ggplot2::aes(y = .data$Higher, label = sprintf("%.0f%%", .data$Higher), vjust = .data$hi_vjust),
          colour = higher_col, fontface = "bold", size = 3.1
        ) +
        ggplot2::scale_x_continuous(breaks = s$x, labels = x_labels, limits = x_limits, expand = c(0, 0)) +
        ggplot2::scale_y_continuous(
          breaks = seq(0, 100, 25),
          labels = function(v) paste0(v, "%"),
          limits = c(0, 108),
          expand = c(0, 0)
        ) +
        ggplot2::labs(
          title = paste0(test_name(), " | ", scope_label),
          x = NULL,
          y = "Group median (%)"
        ) +
        theme_atlas(base_size = 11) +
        ggplot2::theme(
          panel.grid.major.x = ggplot2::element_blank(),
          axis.text.x = ggplot2::element_blank(),
          axis.ticks.x = ggplot2::element_blank(),
          plot.margin = ggplot2::margin(6, 10, 4, 8)
        )

      # --- Panel 2: Subtracted gap (Higher minus Lower, neutral dark ink + shape) ---
      yrange <- range(c(0, s_ok$Gap))
      pad <- max(3, diff(yrange) * 0.30)
      ylim2 <- yrange + c(-pad, pad)
      s_ok$gap_shape <- ifelse(s_ok$Gap > 0, 24L, ifelse(s_ok$Gap < 0, 25L, 21L))
      s_ok$gap_vjust <- ifelse(s_ok$Gap >= 0, -0.9, 1.9)

      p2 <- ggplot2::ggplot(s_ok, ggplot2::aes(x = .data$x, y = .data$Gap))
      p2 <- add_context_layers(p2, ylim2[1], ylim2[2], show_labels = FALSE)
      p2 <- p2 +
        ggplot2::geom_hline(
          yintercept = 0, colour = ATLAS_PALETTE$ink_muted,
          linetype = "dashed", linewidth = 0.65
        ) +
        ggplot2::annotate(
          "text", x = 0.62, y = 0, label = "0 pp (no gap)",
          hjust = 0, vjust = -0.45, colour = ATLAS_PALETTE$ink_muted, size = 3.1
        ) +
        ggplot2::geom_line(
          ggplot2::aes(group = .data$seg),
          colour = ATLAS_PALETTE$ink, linewidth = 1.1
        ) +
        ggplot2::geom_point(
          ggplot2::aes(shape = .data$gap_shape),
          fill = ATLAS_PALETTE$ink, colour = "#FFFFFF", stroke = 0.85, size = 3.1
        ) +
        ggplot2::scale_shape_identity() +
        ggplot2::geom_text(
          ggplot2::aes(label = sprintf("%+.1f", .data$Gap), vjust = .data$gap_vjust),
          colour = ATLAS_PALETTE$ink, fontface = "bold", size = 3.1
        ) +
        ggplot2::scale_x_continuous(breaks = s$x, labels = x_labels, limits = x_limits, expand = c(0, 0)) +
        ggplot2::scale_y_continuous(limits = ylim2, expand = c(0, 0)) +
        ggplot2::labs(
          title = "Subtracted gap (higher group minus lower group)",
          x = NULL,
          y = "Gap: higher - lower (pp)"
        ) +
        theme_atlas(base_size = 11) +
        ggplot2::theme(
          panel.grid.major.x = ggplot2::element_blank(),
          axis.text.x = ggplot2::element_blank(),
          axis.ticks.x = ggplot2::element_blank(),
          plot.margin = ggplot2::margin(6, 10, 4, 8)
        )

      # --- Panel 3: Reporting school count in each group (grouped bars) ---
      max_n <- max(c(s_ok$Lower_n, s_ok$Higher_n, 1), na.rm = TRUE)
      ymax_n <- max_n * 1.28
      bar_w <- 0.24
      bar_gap <- 0.02
      bars_df <- rbind(
        data.frame(
          xmin = s_ok$x - bar_w - bar_gap,
          xmax = s_ok$x - bar_gap,
          tx = s_ok$x - bar_w / 2 - bar_gap,
          n = s_ok$Lower_n,
          fill = lower_col,
          stringsAsFactors = FALSE
        ),
        data.frame(
          xmin = s_ok$x + bar_gap,
          xmax = s_ok$x + bar_w + bar_gap,
          tx = s_ok$x + bar_w / 2 + bar_gap,
          n = s_ok$Higher_n,
          fill = higher_col,
          stringsAsFactors = FALSE
        )
      )

      p3 <- ggplot2::ggplot(bars_df)
      p3 <- add_context_layers(p3, 0, ymax_n, show_labels = FALSE)
      p3 <- p3 +
        ggplot2::geom_rect(
          ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = 0, ymax = .data$n, fill = .data$fill),
          colour = NA
        ) +
        ggplot2::scale_fill_identity() +
        ggplot2::geom_text(
          ggplot2::aes(x = .data$tx, y = .data$n, label = format(.data$n, big.mark = ",", trim = TRUE), colour = .data$fill),
          vjust = -0.35, fontface = "bold", size = 3.0
        ) +
        ggplot2::scale_colour_identity() +
        ggplot2::scale_x_continuous(breaks = s$x, labels = x_labels, limits = x_limits, expand = c(0, 0)) +
        ggplot2::scale_y_continuous(labels = scales::comma, limits = c(0, ymax_n), expand = c(0, 0)) +
        ggplot2::labs(
          title = "Reporting schools in each group",
          x = NULL,
          y = "Schools (#)"
        ) +
        theme_atlas(base_size = 11) +
        ggplot2::theme(
          panel.grid.major.x = ggplot2::element_blank(),
          plot.margin = ggplot2::margin(6, 10, 6, 8)
        )

      requireNamespace("gtable", quietly = TRUE)
      g1 <- ggplot2::ggplotGrob(p1)
      g2 <- ggplot2::ggplotGrob(p2)
      g3 <- ggplot2::ggplotGrob(p3)
      g <- rbind(g1, g2, g3, size = "last")
      panels <- g$layout$t[g$layout$name == "panel"]
      if (length(panels) == 3L) {
        g$heights[panels] <- grid::unit(c(1.25, 1.0, 0.95), "null")
      }
      grid::grid.newpage()
      grid::grid.draw(g)
    }, res = 96, alt = paste(
      "Three-panel chart: top panel shows annual median achievement for the lower-share",
      "and higher-share school groups; middle panel shows the subtracted gap (higher minus",
      "lower in percentage points); bottom panel shows the number of reporting schools in",
      "each group by year."
    ))

    output$time_source_note <- shiny::renderUI({
      notes <- list(
        shiny::tags$p(
          class = "atlas-footnote mt-1 mb-1",
          shiny::tags$strong("* No new test (2019-20 & 2020-21): "),
          "Provincial EQAO assessments were paused during the COVID-19 pandemic, so those two years are omitted."
        )
      )
      if (identical(input$bg, "pct_low_income")) {
        notes[[2]] <- shiny::tags$p(
          class = "atlas-footnote mt-0 mb-2",
          shiny::tags$strong("** Source change (2022-23): "),
          "You may notice a sharp jump in how many schools fall into the lower vs. higher group starting in 2022-23 ",
          "(more schools below the left cutoff and fewer above the right cutoff). This is expected - not a data error. ",
          "In 2022-23, Ontario switched school low-income estimates from the 2016 Census to the 2021 Census, ",
          "which measured 2020 incomes when temporary COVID-19 benefits lowered reported low-income percentages province-wide ",
          "(shifting the typical school from ~15% to ~10%). Because the measurement ruler changed, compare trends within each side of the dotted line rather than across it."
        )
      }
      shiny::tagList(notes)
    })
    
    output$time_table <- shiny::renderTable({
      s <- gaps()
      s$Year <- rel_year_short_ascii(s$Year)
      names(s) <- c("Year", "Lower: schools", "Higher: schools",
                    "Lower median (%)", "Higher median (%)", "Gap (pp)")
      s
    }, digits = 1, na = "No data", rownames = FALSE)
    
    output$note <- shiny::renderText({
      shiny::req(input$tab)
      extra <- switch(
        input$tab,
        explore = paste(
          "A percentage point (pp) is a one-point change in a percentage, such as 10% to 11%. Trend slopes describe the average association across schools; they do not predict an individual school's result or show cause.",
          "Very narrow slider ranges can make the pattern less stable."
        ),
        boards = paste(
          "A percentage point (pp) is a one-point change in a percentage, such as 10% to 11%. Trend slopes describe the average association within each board; they do not predict individual results or show cause.",
          "Each board's background median is the middle reported school value."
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
