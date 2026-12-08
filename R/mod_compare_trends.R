# ==============================================================================
# Figures 2A & 2B: Compare Two Schools + Expanded Achievement Trends
# Owner: Layla
# Stylesheet: www/compare_trends.css
# Standalone test runner: dev/run_mod_compare_trends.R
# ==============================================================================
#
# DATA YOU CAN USE (passed in via `atlas_data`):
# - `atlas_data$schools` (all 8 years, 39,072 rows) or `atlas_data$elementary`
#   (31,918 Elementary rows; use `schools` for lookup so any selected school works,
#   and check `school_level` / `grade_range` when displaying Grade 3 vs Grade 6).
#     Background & support columns (0-1 scale):
#       pct_low_income, pct_no_credential, pct_special_ed, pct_gifted,
#       pct_not_english, pct_new_non_english
#     Achievement columns (0-1 scale):
#       pct_g3_reading, pct_g3_writing, pct_g3_math,
#       pct_g6_reading, pct_g6_writing, pct_g6_math
#     Enrolment & longitudinal caveat columns:
#       enrolment, enrolment_status ("reported" / "suppressed" / "unavailable"),
#       is_eqao_carried_forward (TRUE in 2019-2020 & 2020-2021),
#       is_low_income_break (TRUE in 2022-2023)
#
# Quick console inspection (run from Project/app_code/):
#   library(dplyr); source("R/00_config.R"); source("R/01_data_loader.R"); source("R/03_utils_format.R")
#   atlas_data <- load_atlas_data("data")
#   glimpse(atlas_data$elementary)
#   get_school_record(atlas_data$schools, "004499", "2024-2025")
#   atlas_data$schools |>
#     filter(school_number %in% c("004499", "403075")) |>
#     select(year_short, school_name, enrolment, pct_low_income, pct_g3_reading, pct_g6_math, is_eqao_carried_forward) |>
#     head(16)
#
# STYLE HINTS (keep consistent with report.pdf & STYLE_GUIDE.md):
# - Wrap view in `div(class = "atlas-view", ...)`.
# - Side-by-side cards use `.atlas-school-card.atlas-school-a` (teal #206B62)
#   and `.atlas-school-card.atlas-school-b` (rust #A94F2F).
# - Tabs (Overview / Student background / Achievement) use `.atlas-pill-tab`
#   and `.is-active`; action buttons use `.atlas-btn-primary`.
# - In all ggplot2/ggiraph charts: apply `+ theme_atlas()`, encode A vs B with
#   BOTH colour (`ATLAS_PALETTE$school_a` / `school_b`) AND shape
#   (`ATLAS_SHAPES$a_solid` = 16 / `ATLAS_SHAPES$b_solid` = 18).
# - For Figure 2B (`Explore trends ->` modalDialog): keep y-axis fixed at 0-100%,
#   and draw `is_eqao_carried_forward` (2019-20, 2020-21) with hollow shapes
#   (`ATLAS_SHAPES$a_hollow` = 21, `ATLAS_SHAPES$b_hollow` = 23) and dashed
#   segments labelled "no new test". Flag `is_low_income_break` (2022-23).
# ==============================================================================

compare_labels <- list(
  page_title = "Compare two schools",
  page_subtitle = "Compare student backgrounds first, then test results.",
  tab_overview = "Overview",
  tab_background = "Student background",
  tab_achievement = "Achievement",
  question_overview = "How do these two schools compare at a glance?",
  question_background = "Who does each school serve?",
  question_achievement = "How do their results compare, given who they serve?",
  heading_bg_table = "Student background and support services",
  heading_ach_table = "Academic achievement by grade and subject",
  heading_strip = "Over time",
  trends_button = "Explore trends ->",
  trends_title = "Achievement over eight school years",
  board_median = "School A board median for context"
)

compare_table_board_median_name <- "School A board median"
compare_table_board_median_min_width <- 200L

compare_background <- c(
  "pct_low_income", "pct_no_credential", "pct_special_ed", "pct_gifted"
)

compare_achievement <- c(
  "pct_g3_reading", "pct_g3_writing", "pct_g3_math",
  "pct_g6_reading", "pct_g6_writing", "pct_g6_math"
)

compare_strip_choices <- c(
  "Enrolment (# of students)" = "enrolment",
  "Enrolment (relative %)" = "enrolment_rel",
  setNames(
    c("pct_low_income", "pct_no_credential", "pct_special_ed", "pct_gifted"),
    unname(ATLAS_MEASURE_SHORT_LABELS[c("pct_low_income", "pct_no_credential", "pct_special_ed", "pct_gifted")])
  ),
  "Grade 3 Reading" = "pct_g3_reading",
  "Grade 3 Writing" = "pct_g3_writing",
  "Grade 3 Mathematics" = "pct_g3_math",
  "Grade 6 Reading" = "pct_g6_reading",
  "Grade 6 Writing" = "pct_g6_writing",
  "Grade 6 Mathematics" = "pct_g6_math"
)

compare_achievement_available <- function(record_a, record_b) {
  nrow(record_a) == 1L && nrow(record_b) == 1L &&
    identical(as.character(record_a$school_level[[1]]), "Elementary") &&
    identical(as.character(record_b$school_level[[1]]), "Elementary")
}

compare_strip_choices_for_level <- function(achievement_available) {
  if (isTRUE(achievement_available)) return(compare_strip_choices)
  compare_strip_choices[!grepl("^Grade [36]", names(compare_strip_choices))]
}

compare_actions_ui <- function(ns, achievement_available, selected_year = ATLAS_DEFAULT_YEAR) {
  div(
    class = "compare-actions d-flex flex-wrap justify-content-between align-items-center gap-2 my-3",
    div(
      class = "d-flex align-items-center gap-2",
      tags$label(
        `for` = ns("year"),
        class = "mb-0 fw-semibold small text-muted",
        "Year"
      ),
      selectInput(
        ns("year"),
        label = NULL,
        choices = setNames(rev(ATLAS_YEARS), fmt_year_short(rev(ATLAS_YEARS))),
        selected = selected_year,
        width = "130px",
        selectize = FALSE
      )
    ),
    if (isTRUE(achievement_available)) {
      actionButton(ns("open_relationships"), HTML("Next: Explore relationships &rarr;"), class = "atlas-btn-primary")
    }
  )
}

compare_over_time_ui <- function(ns, achievement_available, selected_measure = "enrolment") {
  tagList(
    div(class = "atlas-kicker", "STEP 2 / TRENDS OVER TIME"),
    h2(class = "h5 fw-bold mt-1", compare_labels$heading_strip),
    p(class = "text-muted small mb-2", "Click any year on the chart to inspect that year in the comparison card above."),
    div(
      class = "strip-controls d-flex flex-wrap align-items-end gap-3 mb-2",
      selectInput(
        ns("strip_measure"),
        label = "Measure",
        choices = compare_strip_choices_for_level(achievement_available),
        selected = selected_measure,
        width = "260px",
        selectize = FALSE
      ),
      div(class = "flex-grow-1", uiOutput(ns("strip_board_controls")))
    ),
    div(
      class = "atlas-strip-plot-wrap mb-2",
      plotOutput(ns("year_strip_plot"), height = "270px", click = ns("strip_click")),
      div(id = ns("year_strip_highlight"), class = "atlas-strip-year-box", `aria-hidden` = "true")
    ),
    uiOutput(ns("strip_readout")),
    reactableOutput(ns("year_strip")),
    uiOutput(ns("strip_note"))
  )
}

compare_tabs_ui <- function(ns, achievement_available, selected_tab = "overview") {
  overview <- tabPanel(
    compare_labels$tab_overview,
    value = "overview",
    p(class = "atlas-subtitle mt-3", compare_labels$question_overview),
    h2(class = "h5 fw-bold mt-3", compare_labels$heading_bg_table),
    p(class = "text-muted small", "Reported school indicators (%). The board median is shown for context, not as a target."),
    reactableOutput(ns("background_table")),
    if (isTRUE(achievement_available)) tagList(
      h2(class = "h5 fw-bold mt-4", compare_labels$heading_ach_table),
      p(class = "text-muted small", "Students meeting the provincial standard (%). Compare like grades and assessments."),
      reactableOutput(ns("achievement_table")),
      uiOutput(ns("gap_sentence"))
    )
  )

  background <- tabPanel(
    compare_labels$tab_background,
    value = "background",
    h2(class = "h5 fw-bold mt-3 mb-2", compare_labels$question_background),
    uiOutput(ns("bg_takeaway")),
    uiOutput(ns("bg_dotpair_key")),
    plotOutput(ns("bg_dotpair"), height = "300px")
  )

  panels <- list(overview, background)
  if (isTRUE(achievement_available)) {
    panels <- append(panels, list(tabPanel(
      compare_labels$tab_achievement,
      value = "achievement",
      h2(class = "h5 fw-bold mt-3 mb-2", compare_labels$question_achievement),
      radioButtons(
        ns("ach_grade"),
        label = NULL,
        choices = c("Both grades" = "both", "Grade 3" = "g3", "Grade 6" = "g6"),
        selected = "both",
        inline = TRUE
      ),
      uiOutput(ns("ach_takeaway")),
      uiOutput(ns("ach_dotpair_key")),
      plotOutput(ns("ach_dotpair"), height = "330px")
    )))
  }

  if (!selected_tab %in% vapply(panels, function(panel) panel$attribs$`data-value`, character(1))) {
    selected_tab <- "overview"
  }

  do.call(tabsetPanel, c(
    list(id = ns("tab"), type = "pills", selected = selected_tab),
    panels
  ))
}

compare_rows_for_records <- function(record_a, record_b, measures) {
  if (nrow(record_a) != 1L || nrow(record_b) != 1L) {
    return(data.frame(
      measure = unname(ATLAS_MEASURE_LABELS[measures]),
      a = NA_real_, b = NA_real_, diff = NA_real_
    ))
  }

  a_values <- as.numeric(unlist(record_a[1, measures], use.names = FALSE))
  b_values <- as.numeric(unlist(record_b[1, measures], use.names = FALSE))

  data.frame(
    measure = unname(ATLAS_MEASURE_LABELS[measures]),
    a = a_values,
    b = b_values,
    diff = b_values - a_values
  )
}

compare_largest_gap <- function(rows, threshold = 0.005) {
  gaps <- abs(rows$diff)
  if (!length(gaps) || all(is.na(gaps))) return(NULL)

  index <- which.max(gaps)
  if (is.na(gaps[index]) || gaps[index] < threshold) return(NULL)

  list(
    index = index,
    measure = rows$measure[[index]],
    gap = gaps[[index]],
    direction = if (rows$diff[[index]] > 0) "higher at School B" else "higher at School A"
  )
}

compare_year_headers <- function(selected_year, measure) {
  headers <- fmt_year_short(ATLAS_YEARS)
  selected_spot <- match(as.character(selected_year), ATLAS_YEARS)
  if (length(selected_spot) == 1L && !is.na(selected_spot)) {
    headers[selected_spot] <- paste0("> ", headers[selected_spot])
  }

  if (identical(measure, "pct_low_income")) {
    break_spot <- match("2022-2023", ATLAS_YEARS)
    headers[break_spot] <- paste0(headers[break_spot], " *")
  }

  headers
}

compare_strip_text <- function(values, status = NULL, measure) {
  if (identical(measure, "enrolment")) {
    return(fmt_enrolment(values, status))
  }
  fmt_pct(values)
}

compare_trend_segments <- function(rows) {
  pieces <- data.frame()

  for (role in c("A", "B")) {
    one <- rows[rows$role == role, , drop = FALSE]
    one <- one[order(one$year_index), , drop = FALSE]
    n <- nrow(one)

    if (n >= 2L) {
      pieces <- rbind(
        pieces,
        data.frame(
          role = role,
          x = one$year_index[seq_len(n - 1L)],
          xend = one$year_index[seq_len(n - 1L) + 1L],
          y = one$value[seq_len(n - 1L)],
          yend = one$value[seq_len(n - 1L) + 1L],
          line_type = ifelse(
            one$carried[seq_len(n - 1L)] | one$carried[seq_len(n - 1L) + 1L],
            "dashed", "solid"
          )
        )
      )
    }
  }

  pieces
}

mod_compare_trends_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "atlas-view atlas-compare-view",

    div(
      class = "compare-page-header d-flex justify-content-between align-items-start flex-wrap gap-2 mb-3",
      div(
        div(class = "atlas-kicker", "STEP 2 / COMPARE SCHOOLS"),
        h1(class = "atlas-title", compare_labels$page_title),
        uiOutput(ns("page_guidance"))
      ),
      actionButton(ns("back_to_map"), HTML("&larr; Back to map"), class = "atlas-btn-ghost")
    ),

    # Side-by-side A / B header cards
    uiOutput(ns("school_cards")),

    uiOutput(ns("compare_actions")),

    uiOutput(ns("status")),

    div(
      class = "atlas-card compare-chart-card",

      uiOutput(ns("compare_tabs"))
    ),

    div(
      class = "atlas-card compare-chart-card mt-3",

      uiOutput(ns("compare_over_time")),

      uiOutput(ns("compare_footnote"))
    ),
    tags$script(HTML(sprintf(
      "(function() {
         var plotId = '%s';
         var boxId = '%s';
         var nYears = %d;
         var state = { coordmap: null, yearIndex: %d };

         function positionBox() {
           var wrap = document.getElementById(plotId);
           var box = document.getElementById(boxId);
           if (!wrap || !box || !state.coordmap || !state.coordmap.panels || !state.coordmap.panels.length) return;
           var img = wrap.querySelector('img');
           if (!img || !img.clientWidth || !img.clientHeight) return;

           var p = state.coordmap.panels[0];
           var dims = state.coordmap.dims || {};
           var w = dims.width || img.naturalWidth || img.clientWidth;
           var h = dims.height || img.naturalHeight || img.clientHeight;
           if (!w || !h) return;

           var sx = img.clientWidth / w;
           var sy = img.clientHeight / h;
           var spanData = p.domain.right - p.domain.left;
           var spanPx = p.range.right - p.range.left;
           if (!spanData) return;

           function xToCss(x) {
             return (p.range.left + ((x - p.domain.left) / spanData) * spanPx) * sx;
           }

           var left = xToCss(state.yearIndex - 0.4);
           var right = xToCss(state.yearIndex + 0.4);
           box.style.left = left + 'px';
           box.style.width = Math.max(0, right - left) + 'px';
           box.style.top = (p.range.top * sy) + 'px';
           box.style.height = Math.max(0, (p.range.bottom - p.range.top) * sy) + 'px';
           box.style.display = 'block';
         }

         $(document).on('shiny:value', '#' + plotId, function(e) {
           if (e.value && e.value.coordmap) {
             state.coordmap = e.value.coordmap;
             setTimeout(positionBox, 0);
             var wrap = document.getElementById(plotId);
             var img = wrap && wrap.querySelector('img');
             if (img) img.addEventListener('load', positionBox, { once: true });
           }
         });

         $(document).on('click', '#' + plotId, function(e) {
           if (!state.coordmap || !state.coordmap.panels || !state.coordmap.panels.length) return;
           var wrap = document.getElementById(plotId);
           var img = wrap && wrap.querySelector('img');
           if (!img || !img.clientWidth) return;
           var rect = img.getBoundingClientRect();
           var p = state.coordmap.panels[0];
           var dims = state.coordmap.dims || {};
           var w = dims.width || img.naturalWidth || img.clientWidth;
           var sx = img.clientWidth / w;
           var xImg = (e.clientX - rect.left) / sx;
           var xData = p.domain.left + ((xImg - p.range.left) / (p.range.right - p.range.left)) * (p.domain.right - p.domain.left);
           var idx = Math.round(xData);
           if (idx >= 1 && idx <= nYears) {
             state.yearIndex = idx;
             positionBox();
           }
         });

         window.addEventListener('resize', positionBox);

         if (window.Shiny && Shiny.addCustomMessageHandler) {
           Shiny.addCustomMessageHandler('atlas-strip-year', function(idx) {
             if (typeof idx === 'number' && idx >= 1 && idx <= nYears) {
               state.yearIndex = idx;
               positionBox();
             }
           });
         }
       })();",
      ns("year_strip_plot"),
      ns("year_strip_highlight"),
      length(ATLAS_YEARS),
      match(ATLAS_DEFAULT_YEAR, ATLAS_YEARS)
    )))
  )
}

mod_compare_trends_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    school_a_row <- reactive({
      get_school_record(atlas_data$schools, app_state$school_a_id, app_state$year)
    })

    school_b_row <- reactive({
      get_school_record(atlas_data$schools, app_state$school_b_id, app_state$year)
    })

    schools_history <- reactive({
      atlas_data$schools |>
        filter(.data$school_number %in% c(app_state$school_a_id, app_state$school_b_id)) |>
        mutate(
          role = if_else(.data$school_number == app_state$school_a_id, "A", "B")
        ) |>
        arrange(.data$year, .data$role)
    })

    problem_message <- reactive({
      year_label <- fmt_year_short(app_state$year)

      if (nrow(school_a_row()) != 1) {
        return(paste0("School A has no record for ", year_label, ". Choose another year or school."))
      }
      if (nrow(school_b_row()) != 1) {
        return(paste0("School B has no record for ", year_label, ". Choose another year or school."))
      }

      NULL
    })

    achievement_available <- reactiveVal(FALSE)
    observe({
      avail <- compare_achievement_available(school_a_row(), school_b_row())
      if (!identical(avail, isolate(achievement_available()))) {
        achievement_available(avail)
      }
    })

    output$page_guidance <- renderUI({
      if (achievement_available()) {
        tagList(
          p(class = "atlas-subtitle", compare_labels$page_subtitle),
          p(
            class = "atlas-next-step",
            tags$strong("First: "), "Use the tabs below or swap either school above. ",
            tags$strong("Next: "), HTML("Click \"Next: Explore relationships &rarr;\" to see province-wide patterns.")
          )
        )
      } else {
        tagList(
          p(class = "atlas-subtitle", "Compare student backgrounds and enrolment for these schools."),
          p(
            class = "atlas-next-step",
            tags$strong("First: "), "Use the tabs below or swap either school above. Achievement results are shown for elementary schools only."
          )
        )
      }
    })

    output$compare_footnote <- renderUI({
      if (achievement_available()) {
        p(
          class = "atlas-footnote mt-3 mb-0",
          "pp = percentage points. | Compare like grades and assessments; unavailable results appear as \"No data.\""
        )
      } else {
        p(
          class = "atlas-footnote mt-3 mb-0",
          "Reported background percentages and enrolment are shown for each school; suppressed counts are marked when needed."
        )
      }
    })

    output$compare_actions <- renderUI({
      compare_actions_ui(ns, achievement_available(), selected_year = isolate(app_state$year))
    })

    output$compare_tabs <- renderUI({
      selected_tab <- isolate(if (is.null(input$tab)) "overview" else input$tab)
      compare_tabs_ui(ns, achievement_available(), selected_tab)
    })

    output$compare_over_time <- renderUI({
      selected_measure <- isolate(input$strip_measure)
      choices <- compare_strip_choices_for_level(achievement_available())
      if (is.null(selected_measure) || !selected_measure %in% unname(choices)) {
        selected_measure <- "enrolment"
      }
      compare_over_time_ui(ns, achievement_available(), selected_measure)
    })

    output$status <- renderUI({
      problem <- problem_message()

      if (is.null(problem)) {
        return(NULL)
      }

      div(class = "alert alert-info", role = "status", problem)
    })

    compare_rows <- function(measures) {
      compare_rows_for_records(school_a_row(), school_b_row(), measures)
    }

    latest_history_row <- function(role_tag) {
      h <- schools_history()
      sub <- h[h$role == role_tag, , drop = FALSE]
      if (nrow(sub) == 0L) return(sub)
      sub[nrow(sub), , drop = FALSE]
    }

    board_peers <- reactive({
      rec_a <- latest_history_row("A")
      req(nrow(rec_a) == 1)

      atlas_data$schools[
        atlas_data$schools$board_number == rec_a$board_number &
          atlas_data$schools$school_level == rec_a$school_level, ]
    })

    board_peers_b <- reactive({
      rec_b <- latest_history_row("B")
      req(nrow(rec_b) == 1)

      atlas_data$schools[
        atlas_data$schools$board_number == rec_b$board_number &
          atlas_data$schools$school_level == rec_b$school_level, ]
    })

    board_medians <- function(measures) {
      peers <- board_peers()
      peers <- peers[peers$year == app_state$year, ]

      medians <- c()
      for (m in measures) {
        medians <- c(medians, median(peers[[m]], na.rm = TRUE))
      }

      medians
    }

    gap_takeaway <- function(measures) {
      rows <- compare_rows(measures)
      largest <- compare_largest_gap(rows)

      if (is.null(largest) && all(is.na(rows$diff))) {
        return(p(class = "text-muted", "These schools have no shared values to compare for this year."))
      }

      if (is.null(largest)) {
        return(p("The two schools report the same values on every measure shown."))
      }

      is_b_higher <- identical(largest$direction, "higher at School B")
      rec_higher <- if (is_b_higher) school_b_row() else school_a_row()
      higher_colour <- if (is_b_higher) ATLAS_PALETTE$school_b else ATLAS_PALETTE$school_a
      higher_label <- if (is_b_higher) {
        if (nrow(rec_higher) == 1L) paste0("School B (", rec_higher$school_name, ")") else "School B"
      } else {
        if (nrow(rec_higher) == 1L) paste0("School A (", rec_higher$school_name, ")") else "School A"
      }

      p(
        "Biggest difference: ",
        strong(largest$measure, .noWS = "after"),
        paste0(", ", round(largest$gap * 100), " percentage points higher at "),
        span(style = paste0("color:", higher_colour, "; font-weight:700;"), higher_label, .noWS = "after"),
        "."
      )
    }

    table_theme <- function() {
      reactableTheme(
        color = ATLAS_PALETTE$ink,
        backgroundColor = ATLAS_PALETTE$surface,
        borderColor = ATLAS_PALETTE$border,
        style = list(fontFamily = "inherit", fontSize = "14px")
      )
    }

    compare_table <- function(measures) {
      rows <- compare_rows(measures)
      rows$board <- board_medians(measures)

      reactable(
        rows[, c("measure", "a", "b", "diff", "board")],
        columns = list(
          measure = colDef(name = "", minWidth = 260),
          a = colDef(
            name = "A",
            align = "right",
            headerStyle = list(color = ATLAS_PALETTE$school_a),
            style = list(color = ATLAS_PALETTE$school_a, fontWeight = "600"),
            cell = function(value) fmt_pct(value)
          ),
          b = colDef(
            name = "B",
            align = "right",
            headerStyle = list(color = ATLAS_PALETTE$school_b),
            style = list(color = ATLAS_PALETTE$school_b, fontWeight = "600"),
            cell = function(value) fmt_pct(value)
          ),
          diff = colDef(
            name = "B - A",
            align = "right",
            cell = function(value) fmt_pp_diff(value)
          ),
          board = colDef(
            name = compare_table_board_median_name,
            align = "right",
            minWidth = compare_table_board_median_min_width,
            style = list(color = ATLAS_PALETTE$ink_muted),
            cell = function(value) fmt_pct(value)
          )
        ),
        sortable = FALSE,
        bordered = FALSE,
        class = "atlas-compare-table",
        theme = table_theme()
      )
    }

    observeEvent(input$year, {
      if (!identical(input$year, app_state$year)) {
        app_state$year <- input$year
      }
    })

    observeEvent(app_state$year, {
      if (!identical(app_state$year, input$year)) {
        updateSelectInput(session, "year", selected = app_state$year)
      }
      idx <- match(app_state$year, ATLAS_YEARS)
      if (!is.na(idx)) {
        session$sendCustomMessage("atlas-strip-year", idx)
      }
    })

    output$background_table <- renderReactable({
      req(is.null(problem_message()))
      compare_table(compare_background)
    })

    output$achievement_table <- renderReactable({
      req(achievement_available())
      req(is.null(problem_message()))
      compare_table(compare_achievement)
    })

    output$gap_sentence <- renderUI({
      req(achievement_available())
      req(is.null(problem_message()))
      div(class = "mt-2", gap_takeaway(compare_achievement))
    })

    strip_active_measure <- reactive({
      req(input$strip_measure)
      measure <- input$strip_measure
      if (!achievement_available() &&
          !measure %in% compare_strip_choices_for_level(FALSE)) {
        return("enrolment")
      }
      measure
    })

    strip_same_board <- reactive({
      rec_a <- latest_history_row("A")
      rec_b <- latest_history_row("B")
      nrow(rec_a) == 1L && nrow(rec_b) == 1L &&
        identical(rec_a$board_number, rec_b$board_number)
    })

    output$strip_board_controls <- renderUI({
      rec_a <- latest_history_row("A")
      rec_b <- latest_history_row("B")
      same <- strip_same_board()

      val_a <- isolate(if (is.null(input$strip_board_a)) TRUE else isTRUE(input$strip_board_a))
      val_b <- isolate(if (is.null(input$strip_board_b)) FALSE else isTRUE(input$strip_board_b))

      board_a_name <- if (nrow(rec_a) == 1L) rec_a$board_name else "School A board"
      board_b_name <- if (nrow(rec_b) == 1L) rec_b$board_name else "School B board"

      dotted_swatch <- function(colour) {
        span(
          `aria-hidden` = "true",
          style = paste0(
            "display:inline-block; width:22px; height:0; vertical-align:middle; ",
            "margin-right:6px; border-top:2.5px dotted ", colour, ";"
          )
        )
      }

      if (same) {
        return(div(
          class = "d-flex flex-wrap align-items-center gap-3",
          checkboxInput(
            ns("strip_board_a"),
            label = span(
              dotted_swatch(ATLAS_PALETTE$ink_muted),
              "Board median: ",
              strong(board_a_name),
              span(class = "text-muted small", " (same board for A & B)")
            ),
            value = val_a,
            width = "auto"
          )
        ))
      }

      div(
        class = "d-flex flex-wrap align-items-center gap-3",
        checkboxInput(
          ns("strip_board_a"),
          label = span(
            dotted_swatch(ATLAS_PALETTE$school_a),
            "Board A median: ",
            span(style = paste0("color:", ATLAS_PALETTE$school_a, "; font-weight:600;"), board_a_name)
          ),
          value = val_a,
          width = "auto"
        ),
        checkboxInput(
          ns("strip_board_b"),
          label = span(
            dotted_swatch(ATLAS_PALETTE$school_b),
            "Board B median: ",
            span(style = paste0("color:", ATLAS_PALETTE$school_b, "; font-weight:600;"), board_b_name)
          ),
          value = val_b,
          width = "auto"
        )
      )
    })

    enrolment_relative_pct <- function(values, status = NULL) {
      clean <- as.numeric(values)
      if (!is.null(status)) {
        clean[!(status %in% "reported")] <- NA_real_
      }
      first_valid <- which(!is.na(clean) & clean > 0)[1]
      if (is.na(first_valid)) return(rep(NA_real_, length(clean)))
      base_val <- clean[[first_valid]]
      (clean - base_val) / base_val * 100
    }

    fmt_signed_pct <- function(x) {
      vapply(x, function(v) {
        if (is.na(v)) return("No data")
        r <- round(v)
        if (r > 0) paste0("+", r, "%") else paste0(r, "%")
      }, character(1))
    }

    strip_measure_label <- function(measure) {
      if (identical(measure, "enrolment")) return("Enrolment (# of students)")
      if (identical(measure, "enrolment_rel")) return("Enrolment (relative %)")
      unname(ATLAS_MEASURE_LABELS[measure])
    }

    compute_board_trend <- function(peers, measure) {
      is_enrolment <- identical(measure, "enrolment")
      is_enrolment_rel <- identical(measure, "enrolment_rel")
      source_col <- if (is_enrolment_rel) "enrolment" else measure
      scale_factor <- if (is_enrolment || is_enrolment_rel) 1 else 100

      values <- vapply(ATLAS_YEARS, function(yr) {
        yr_peers <- peers[peers$year == yr, , drop = FALSE]
        vals <- as.numeric(yr_peers[[source_col]])
        if (is_enrolment || is_enrolment_rel) {
          vals[!(yr_peers$enrolment_status %in% "reported")] <- NA_real_
        }
        if (all(is.na(vals))) NA_real_ else median(vals, na.rm = TRUE) * scale_factor
      }, numeric(1))

      if (is_enrolment_rel) {
        values <- enrolment_relative_pct(values)
      }

      data.frame(year_index = seq_along(ATLAS_YEARS), value = values)
    }

    strip_board_trend_a <- reactive({
      compute_board_trend(board_peers(), strip_active_measure())
    })

    strip_board_trend_b <- reactive({
      compute_board_trend(board_peers_b(), strip_active_measure())
    })

    observeEvent(input$strip_click, {
      clicked <- round(input$strip_click$x)
      if (!is.na(clicked) && clicked >= 1L && clicked <= length(ATLAS_YEARS)) {
        app_state$year <- ATLAS_YEARS[[clicked]]
      }
    })

    output$year_strip_plot <- renderPlot({
      history <- schools_history()
      measure <- strip_active_measure()

      is_enrolment <- identical(measure, "enrolment")
      is_enrolment_rel <- identical(measure, "enrolment_rel")
      is_eqao <- measure %in% compare_achievement
      source_col <- if (is_enrolment_rel) "enrolment" else measure
      scale_factor <- if (is_enrolment || is_enrolment_rel) 1 else 100

      rows <- data.frame(
        role = character(),
        year_index = integer(),
        value = numeric(),
        carried = logical(),
        stringsAsFactors = FALSE
      )

      for (role in c("A", "B")) {
        one <- history[history$role == role, ]
        spots <- match(ATLAS_YEARS, one$year)
        vals <- as.numeric(one[[source_col]][spots]) * scale_factor
        if (is_enrolment || is_enrolment_rel) {
          status <- one$enrolment_status[spots]
          vals[!(status %in% "reported")] <- NA_real_
          if (is_enrolment_rel) {
            vals <- enrolment_relative_pct(vals)
          }
        }
        carried <- if (is_eqao) {
          isTRUE_vec <- one$is_eqao_carried_forward[spots]
          !is.na(isTRUE_vec) & isTRUE_vec
        } else {
          rep(FALSE, length(ATLAS_YEARS))
        }

        rows <- rbind(
          rows,
          data.frame(
            role = role,
            year_index = seq_along(ATLAS_YEARS),
            value = vals,
            carried = carried,
            stringsAsFactors = FALSE
          )
        )
      }

      rows <- rows[!is.na(rows$value), , drop = FALSE]
      req(nrow(rows) > 0)

      rows$shape_code <- ifelse(
        rows$role == "A",
        ifelse(rows$carried, ATLAS_SHAPES$a_hollow, ATLAS_SHAPES$a_solid),
        ifelse(rows$carried, ATLAS_SHAPES$b_hollow, ATLAS_SHAPES$b_solid)
      )

      pieces <- compare_trend_segments(rows)
      rec_a <- latest_history_row("A")
      rec_b <- latest_history_row("B")
      label_a <- if (nrow(rec_a) == 1L) paste0("A: ", rec_a$school_name) else "School A"
      label_b <- if (nrow(rec_b) == 1L) paste0("B: ", rec_b$school_name) else "School B"

      p <- ggplot()

      if (is_enrolment_rel) {
        p <- p +
          geom_hline(
            yintercept = 0,
            colour = ATLAS_PALETTE$border,
            linewidth = 0.7
          )
      }

      if (is_eqao) {
        p <- p +
          annotate(
            "text", x = 3.5, y = 4, label = "no new test",
            colour = ATLAS_PALETTE$ink_muted, size = 3.3
          )
      } else if (identical(measure, "pct_low_income")) {
        p <- p +
          geom_vline(
            xintercept = 5.5,
            colour = ATLAS_PALETTE$ink_muted,
            linetype = "dotted",
            linewidth = 0.6
          )
      }

      same_board <- strip_same_board()
      show_board_a <- if (is.null(input$strip_board_a)) TRUE else isTRUE(input$strip_board_a)
      show_board_b <- !same_board && isTRUE(input$strip_board_b)
      board_a_colour <- if (same_board) ATLAS_PALETTE$ink_muted else ATLAS_PALETTE$school_a

      if (show_board_a) {
        p <- p +
          geom_line(
            data = strip_board_trend_a(),
            aes(x = year_index, y = value),
            colour = board_a_colour,
            alpha = if (same_board) 0.9 else 0.65,
            linetype = "dotted",
            linewidth = 0.9,
            na.rm = TRUE
          )
      }

      if (show_board_b) {
        p <- p +
          geom_line(
            data = strip_board_trend_b(),
            aes(x = year_index, y = value),
            colour = ATLAS_PALETTE$school_b,
            alpha = 0.75,
            linetype = "dotted",
            linewidth = 0.9,
            na.rm = TRUE
          )
      }

      if (nrow(pieces) > 0) {
        p <- p +
          geom_segment(
            data = pieces,
            aes(x = x, xend = xend, y = y, yend = yend, colour = role, linetype = line_type),
            linewidth = 1, na.rm = TRUE
          )
      }

      p <- p +
        geom_point(
          data = rows,
          aes(x = year_index, y = value, colour = role, shape = shape_code),
          size = 3.4, fill = "white", stroke = 1.15, na.rm = TRUE
        ) +
        scale_colour_manual(
          values = c(A = ATLAS_PALETTE$school_a, B = ATLAS_PALETTE$school_b),
          labels = c(A = label_a, B = label_b)
        ) +
        guides(colour = guide_legend(
          override.aes = list(shape = c(ATLAS_SHAPES$a_solid, ATLAS_SHAPES$b_solid))
        )) +
        scale_linetype_identity() +
        scale_shape_identity() +
        scale_x_continuous(
          breaks = seq_along(ATLAS_YEARS),
          labels = fmt_year_short(ATLAS_YEARS),
          limits = c(0.6, length(ATLAS_YEARS) + 0.4)
        ) +
        labs(
          title = strip_measure_label(measure),
          x = NULL,
          y = if (is_enrolment) {
            "Students enrolled"
          } else if (is_enrolment_rel) {
            "% change vs first reported year"
          } else if (is_eqao) {
            "Students meeting the provincial standard"
          } else {
            "%"
          }
        ) +
        theme_atlas(base_size = 11.5)

      if (is_enrolment) {
        p + scale_y_continuous(limits = c(0, NA), labels = scales::comma)
      } else if (is_enrolment_rel) {
        p + scale_y_continuous(labels = function(x) ifelse(x > 0, paste0("+", x, "%"), paste0(x, "%")))
      } else if (is_eqao) {
        p + scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%"))
      } else {
        p + scale_y_continuous(limits = c(0, NA), labels = function(x) paste0(x, "%"))
      }
    }, res = 96)

    output$strip_readout <- renderUI({
      history <- schools_history()
      measure <- strip_active_measure()
      is_enrolment <- identical(measure, "enrolment")
      is_enrolment_rel <- identical(measure, "enrolment_rel")
      yr_index <- match(app_state$year, ATLAS_YEARS)

      history_a <- history[history$role == "A", ]
      history_b <- history[history$role == "B", ]
      spots_a <- match(ATLAS_YEARS, history_a$year)
      spots_b <- match(ATLAS_YEARS, history_b$year)

      board_a_val <- strip_board_trend_a()$value[[yr_index]]
      show_board_a <- if (is.null(input$strip_board_a)) TRUE else isTRUE(input$strip_board_a)
      show_board_b <- !strip_same_board() && isTRUE(input$strip_board_b)
      board_b_val <- if (show_board_b) strip_board_trend_b()$value[[yr_index]] else NA_real_

      rec_a <- school_a_row()
      rec_b <- school_b_row()
      board_a_name <- if (nrow(rec_a) == 1L) rec_a$board_name else "Board A"
      board_b_name <- if (nrow(rec_b) == 1L) rec_b$board_name else "Board B"

      fmt_board_val <- function(v) {
        if (is.na(v)) return("No data")
        if (is_enrolment) return(scales::comma(round(v)))
        if (is_enrolment_rel) return(fmt_signed_pct(v))
        paste0(round(v), "%")
      }

      if (is_enrolment) {
        a_val <- as.numeric(history_a$enrolment[spots_a])[[yr_index]]
        b_val <- as.numeric(history_b$enrolment[spots_b])[[yr_index]]
        a_status <- history_a$enrolment_status[spots_a][[yr_index]]
        b_status <- history_b$enrolment_status[spots_b][[yr_index]]
        a_text <- fmt_enrolment(a_val, a_status)
        b_text <- fmt_enrolment(b_val, b_status)
        diff_text <- if (is.na(a_val) || is.na(b_val) ||
                         !(a_status %in% "reported") || !(b_status %in% "reported")) {
          "No data"
        } else {
          d <- round(b_val - a_val)
          if (d > 0) paste0("+", scales::comma(d)) else scales::comma(d)
        }
      } else if (is_enrolment_rel) {
        a_series <- enrolment_relative_pct(history_a$enrolment[spots_a], history_a$enrolment_status[spots_a])
        b_series <- enrolment_relative_pct(history_b$enrolment[spots_b], history_b$enrolment_status[spots_b])
        a_val <- a_series[[yr_index]]
        b_val <- b_series[[yr_index]]
        a_text <- fmt_signed_pct(a_val)
        b_text <- fmt_signed_pct(b_val)
        diff_text <- fmt_pp_diff((b_val - a_val) / 100)
      } else {
        a_val <- as.numeric(history_a[[measure]][spots_a])[[yr_index]]
        b_val <- as.numeric(history_b[[measure]][spots_b])[[yr_index]]
        a_text <- fmt_pct(a_val)
        b_text <- fmt_pct(b_val)
        diff_text <- fmt_pp_diff(b_val - a_val)
      }

      measure_label <- strip_measure_label(measure)

      p(
        class = "mt-1 mb-2",
        strong(paste0("Selected year ", fmt_year_short(app_state$year), " (", measure_label, "): ")),
        span(style = paste0("color:", ATLAS_PALETTE$school_a, "; font-weight:600;"), paste("A", a_text)),
        " | ",
        span(style = paste0("color:", ATLAS_PALETTE$school_b, "; font-weight:600;"), paste("B", b_text)),
        " | ",
        paste("Difference (B - A):", diff_text),
        if (show_board_a) tagList(
          " | ",
          if (strip_same_board()) {
            span(strong(board_a_name), paste0(" median: ", fmt_board_val(board_a_val)))
          } else {
            span(
              style = paste0("color:", ATLAS_PALETTE$school_a, ";"),
              paste0(board_a_name, " median: ", fmt_board_val(board_a_val))
            )
          }
        ),
        if (show_board_b) tagList(
          " | ",
          span(
            style = paste0("color:", ATLAS_PALETTE$school_b, ";"),
            paste0(board_b_name, " median: ", fmt_board_val(board_b_val))
          )
        )
      )
    })

    output$year_strip <- renderReactable({
      history <- schools_history()
      measure <- strip_active_measure()

      history_a <- history[history$role == "A", ]
      history_b <- history[history$role == "B", ]

      spots_a <- match(ATLAS_YEARS, history_a$year)
      spots_b <- match(ATLAS_YEARS, history_b$year)

      if (identical(measure, "enrolment")) {
        a_values <- as.numeric(history_a$enrolment[spots_a])
        b_values <- as.numeric(history_b$enrolment[spots_b])
        a_status <- history_a$enrolment_status[spots_a]
        b_status <- history_b$enrolment_status[spots_b]
        a_text <- compare_strip_text(a_values, a_status, measure)
        b_text <- compare_strip_text(b_values, b_status, measure)
        diff_text <- vapply(seq_along(ATLAS_YEARS), function(i) {
          if (is.na(a_values[[i]]) || is.na(b_values[[i]]) ||
              !(a_status[[i]] %in% "reported") || !(b_status[[i]] %in% "reported")) {
            return("No data")
          }
          d <- round(b_values[[i]] - a_values[[i]])
          if (d > 0) paste0("+", scales::comma(d)) else scales::comma(d)
        }, character(1))
      } else if (identical(measure, "enrolment_rel")) {
        a_rel <- enrolment_relative_pct(history_a$enrolment[spots_a], history_a$enrolment_status[spots_a])
        b_rel <- enrolment_relative_pct(history_b$enrolment[spots_b], history_b$enrolment_status[spots_b])
        a_text <- fmt_signed_pct(a_rel)
        b_text <- fmt_signed_pct(b_rel)
        diff_text <- fmt_pp_diff((b_rel - a_rel) / 100)
      } else {
        a_values <- as.numeric(history_a[[measure]][spots_a])
        b_values <- as.numeric(history_b[[measure]][spots_b])
        a_text <- compare_strip_text(a_values, measure = measure)
        b_text <- compare_strip_text(b_values, measure = measure)
        diff_text <- fmt_pp_diff(b_values - a_values)
      }

      headers <- compare_year_headers(app_state$year, measure)

      strip <- data.frame(
        School = c("A", "B", "B - A"),
        rbind(a_text, b_text, diff_text),
        row.names = NULL
      )
      names(strip) <- c("School", headers)

      row_colour <- function(index) {
        if (identical(index, 1L)) {
          ATLAS_PALETTE$school_a
        } else if (identical(index, 2L)) {
          ATLAS_PALETTE$school_b
        } else {
          ATLAS_PALETTE$ink_strong
        }
      }

      strip_columns <- list(
        School = colDef(
          align = "left",
          minWidth = 70,
          style = function(value, index) {
            list(color = row_colour(index), fontWeight = "700")
          }
        )
      )
      selected_spot <- match(app_state$year, ATLAS_YEARS)
      for (j in seq_along(headers)) {
        is_selected <- identical(j, selected_spot)
        strip_columns[[headers[[j]]]] <- colDef(
          name = headers[[j]],
          align = "center",
          minWidth = 80,
          style = if (is_selected) {
            function(value, index) {
              list(
                color = row_colour(index),
                backgroundColor = ATLAS_PALETTE$highlight,
                fontWeight = "700"
              )
            }
          } else {
            function(value, index) {
              list(color = row_colour(index), fontWeight = "600")
            }
          }
        )
      }

      reactable(
        strip,
        defaultColDef = colDef(align = "center", minWidth = 80),
        columns = strip_columns,
        sortable = FALSE,
        bordered = FALSE,
        class = "atlas-compare-table",
        theme = table_theme()
      )
    })

    output$strip_note <- renderUI({
      measure <- strip_active_measure()
      notes <- c("Click any year on the chart to switch the selected year.")

      if (measure %in% compare_achievement) {
        notes <- c(
          notes,
          "Hollow markers and dashed lines: 2019-20 and 2020-21 had no new provincial tests, so they repeat 2018-19."
        )
      } else if (identical(measure, "enrolment_rel")) {
        notes <- c(
          notes,
          "Relative enrolment shows % change compared with each school's (or board median's) first reported year in the 8-year window."
        )
      } else if (identical(measure, "pct_low_income")) {
        notes <- c(
          notes,
          "* The low-income data source changed in 2022-23, so earlier years are not directly comparable."
        )
      }

      p(class = "atlas-footnote mt-2", paste(notes, collapse = " "))
    })

    achievement_shown <- reactive({
      req(input$ach_grade)

      if (input$ach_grade == "g3") {
        compare_achievement[1:3]
      } else if (input$ach_grade == "g6") {
        compare_achievement[4:6]
      } else {
        compare_achievement
      }
    })

    output$bg_takeaway <- renderUI({
      req(is.null(problem_message()))
      gap_takeaway(compare_background)
    })

    output$ach_takeaway <- renderUI({
      req(is.null(problem_message()))
      gap_takeaway(achievement_shown())
    })

    dotpair_key_ui <- function() {
      rec_a <- school_a_row()
      rec_b <- school_b_row()
      name_a <- if (nrow(rec_a) == 1L) rec_a$school_name else "School A"
      name_b <- if (nrow(rec_b) == 1L) rec_b$school_name else "School B"
      board_a <- if (nrow(rec_a) == 1L) rec_a$board_name else "School A board"
      same_board <- strip_same_board()
      tick_colour <- if (same_board) ATLAS_PALETTE$ink_muted else ATLAS_PALETTE$school_a

      div(
        class = "atlas-dotpair-key d-flex flex-wrap align-items-center gap-3 mb-2",
        span(
          class = "d-inline-flex align-items-center gap-1",
          span(
            `aria-hidden` = "true",
            style = paste0(
              "display:inline-block; width:10px; height:10px; border-radius:50%; background:",
              ATLAS_PALETTE$school_a, ";"
            )
          ),
          span(
            style = paste0("color:", ATLAS_PALETTE$school_a, "; font-weight:600;"),
            paste0("A: ", name_a)
          )
        ),
        span(
          class = "d-inline-flex align-items-center gap-1",
          span(
            `aria-hidden` = "true",
            style = paste0(
              "display:inline-block; width:9px; height:9px; transform:rotate(45deg); background:",
              ATLAS_PALETTE$school_b, "; margin-right:2px;"
            )
          ),
          span(
            style = paste0("color:", ATLAS_PALETTE$school_b, "; font-weight:600;"),
            paste0("B: ", name_b)
          )
        ),
        span(
          class = "d-inline-flex align-items-center gap-1",
          span(
            `aria-hidden` = "true",
            style = "display:inline-block; width:3px; height:18px; background:#111111; border-radius:1px; margin-right:2px;"
          ),
          if (same_board) {
            span(strong(board_a), " median")
          } else {
            span(
              span(style = paste0("color:", ATLAS_PALETTE$school_a, "; font-weight:600;"), board_a),
              " median"
            )
          }
        )
      )
    }

    output$bg_dotpair_key <- renderUI({
      req(is.null(problem_message()))
      dotpair_key_ui()
    })

    output$ach_dotpair_key <- renderUI({
      req(is.null(problem_message()))
      dotpair_key_ui()
    })

    dotpair_plot <- function(measures) {
      req(is.null(problem_message()))
      rows <- compare_rows(measures)

      rows$a <- rows$a * 100
      rows$b <- rows$b * 100
      rows$board <- board_medians(measures) * 100

      rows$y <- rev(seq_len(nrow(rows)))

      rows$a_y <- rows$y
      rows$b_y <- rows$y
      same <- !is.na(rows$a) & !is.na(rows$b) & rows$a == rows$b
      rows$a_y[same] <- rows$y[same] + 0.11
      rows$b_y[same] <- rows$y[same] - 0.11

      ggplot(rows) +
        geom_segment(
          aes(x = a, xend = b, y = y, yend = y),
          colour = ATLAS_PALETTE$border, linewidth = 1.2, na.rm = TRUE
        ) +
        geom_segment(
          aes(x = board, xend = board, y = y - 0.28, yend = y + 0.28),
          colour = "#111111", linewidth = 1.6, lineend = "round", na.rm = TRUE
        ) +
        geom_point(
          aes(x = a, y = a_y),
          colour = ATLAS_PALETTE$school_a, shape = ATLAS_SHAPES$a_solid,
          size = 4, na.rm = TRUE
        ) +
        geom_point(
          aes(x = b, y = b_y),
          colour = ATLAS_PALETTE$school_b, shape = ATLAS_SHAPES$b_solid,
          size = 5, na.rm = TRUE
        ) +
        scale_y_continuous(breaks = rows$y, labels = rows$measure) +
        scale_x_continuous(limits = c(0, NA), labels = function(x) paste0(x, "%")) +
        labs(
          x = "Percent of students",
          y = NULL
        ) +
        theme_atlas()
    }

    output$bg_dotpair <- renderPlot({
      dotpair_plot(compare_background)
    }, res = 96, alt = paste(
      "Dot plot comparing four student background percentages for two schools.",
      "The horizontal axis is percent. Circles show School A, diamonds show School B,",
      "and vertical ticks show School A's board median."
    ))

    output$ach_dotpair <- renderPlot({
      dotpair_plot(achievement_shown())
    }, res = 96, alt = paste(
      "Dot plot comparing student achievement percentages for School A and School B",
      "across the selected grades and subjects. The horizontal axis is percent of",
      "students meeting the provincial standard. Circles show School A, diamonds show",
      "School B, and vertical ticks show School A's board median."
    ))

    output$school_cards <- renderUI({
      rec_a <- school_a_row()
      rec_b <- school_b_row()

      make_card <- function(rec, role_tag, role_label, card_class, btn_id) {
        name <- if (nrow(rec) == 1L) rec$school_name else "Select a school"
        meta <- if (nrow(rec) == 1L) {
          paste0(
            rec$board_name, " | ", rec$school_type, " | Grades: ",
            rec$grade_range, " | ", fmt_enrolment(rec$enrolment, rec$enrolment_status), " students"
          )
        } else {
          paste("No record for", fmt_year_short(app_state$year))
        }

        div(
          class = paste("atlas-school-card", card_class),
          div(
            class = "d-flex justify-content-between align-items-start gap-2",
            div(
              div(class = "atlas-kicker", paste(role_tag, "/", role_label)),
              h2(class = "h5 fw-bold mb-1", name),
              div(class = "text-muted small", meta)
            ),
            actionButton(ns(btn_id), "Change", class = "atlas-btn-ghost btn-sm")
          )
        )
      }

      div(
        class = "atlas-compare-grid",
        make_card(rec_a, "A", "FROM THE MAP", "atlas-school-a", "change_a"),
        make_card(rec_b, "B", "COMPARISON SCHOOL", "atlas-school-b", "change_b")
      )
    })

    observeEvent(input$back_to_map, {
      navigate_to(app_state, "map", record_history = FALSE)
    })

    observeEvent(input$change_a, {
      app_state$change_target <- "A"
      navigate_to(app_state, "match")
    })

    observeEvent(input$change_b, {
      app_state$change_target <- "B"
      navigate_to(app_state, "match")
    })

    observeEvent(input$open_relationships, {
      req(achievement_available())
      rec_a <- school_a_row()

      if (nrow(rec_a) == 1L) {
        ctx <- app_state$rel_context
        ctx$board_a <- rec_a$board_number
        app_state$rel_context <- ctx
      }

      navigate_to(app_state, "relationships")
    })
  })
}
