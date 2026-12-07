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
  "Enrolment" = "enrolment",
  "Low-income share" = "pct_low_income",
  "Parents without a credential" = "pct_no_credential",
  "Special education" = "pct_special_ed",
  "Gifted" = "pct_gifted",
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

compare_actions_ui <- function(ns, achievement_available) {
  div(
    class = "compare-actions d-flex flex-wrap justify-content-end align-items-center gap-2 my-3",
    if (isTRUE(achievement_available)) {
      actionButton(ns("open_trends"), compare_labels$trends_button, class = "atlas-btn-primary")
    },
    if (isTRUE(achievement_available)) {
      actionButton(ns("open_relationships"), "Explore relationship ->", class = "atlas-btn-primary")
    },
    selectInput(
      ns("year"),
      label = NULL,
      choices = setNames(ATLAS_YEARS, fmt_year_short(ATLAS_YEARS)),
      selected = ATLAS_DEFAULT_YEAR,
      width = "130px",
      selectize = FALSE
    )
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
    ),
    h2(class = "h5 fw-bold mt-4", compare_labels$heading_strip),
    selectInput(
      ns("strip_measure"),
      label = "Measure",
      choices = compare_strip_choices_for_level(achievement_available),
      selected = "enrolment",
      width = "260px",
      selectize = FALSE
    ),
    reactableOutput(ns("year_strip")),
    uiOutput(ns("strip_note"))
  )

  background <- tabPanel(
    compare_labels$tab_background,
    value = "background",
    p(class = "atlas-subtitle mt-3", compare_labels$question_background),
    uiOutput(ns("bg_takeaway")),
    p(
      class = "atlas-dotpair-key",
      "Circle = School A; diamond = School B; vertical tick = School A board median."
    ),
    plotOutput(ns("bg_dotpair"), height = "300px")
  )

  panels <- list(overview, background)
  if (isTRUE(achievement_available)) {
    panels <- append(panels, list(tabPanel(
      compare_labels$tab_achievement,
      value = "achievement",
      p(class = "atlas-subtitle mt-3", compare_labels$question_achievement),
      radioButtons(
        ns("ach_grade"),
        label = NULL,
        choices = c("Both grades" = "both", "Grade 3" = "g3", "Grade 6" = "g6"),
        selected = "both",
        inline = TRUE
      ),
      uiOutput(ns("ach_takeaway")),
      p(
        class = "atlas-dotpair-key",
        "Circle = School A; diamond = School B; vertical tick = School A board median."
      ),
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
      actionButton(ns("back_to_map"), "<- Back to map", class = "atlas-btn-ghost")
    ),

    # Side-by-side A / B header cards
    uiOutput(ns("school_cards")),

    uiOutput(ns("compare_actions")),

    uiOutput(ns("status")),

    div(
      class = "atlas-card compare-chart-card",

      uiOutput(ns("compare_tabs")),

      uiOutput(ns("compare_footnote"))
    )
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

    achievement_available <- reactive({
      compare_achievement_available(school_a_row(), school_b_row())
    })

    output$page_guidance <- renderUI({
      if (achievement_available()) {
        tagList(
          p(class = "atlas-subtitle", compare_labels$page_subtitle),
          p(class = "atlas-next-step", "Choose a tab to compare backgrounds, achievement, or trends.")
        )
      } else {
        tagList(
          p(class = "atlas-subtitle", "Compare student backgrounds and enrolment for these schools."),
          p(class = "atlas-next-step", "Achievement results are shown for elementary schools only.")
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
      compare_actions_ui(ns, achievement_available())
    })

    output$compare_tabs <- renderUI({
      selected_tab <- if (is.null(input$tab)) "overview" else input$tab
      compare_tabs_ui(ns, achievement_available(), selected_tab)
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

    board_peers <- reactive({
      rec_a <- school_a_row()
      req(nrow(rec_a) == 1)

      atlas_data$schools[
        atlas_data$schools$board_number == rec_a$board_number &
          atlas_data$schools$school_level == rec_a$school_level, ]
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

      p(
        "Biggest difference: ",
        strong(largest$measure),
        paste0(", ", round(largest$gap * 100), " percentage points ", largest$direction, ".")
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
            style = list(color = ATLAS_PALETTE$school_a, fontWeight = "600"),
            cell = function(value) fmt_pct(value)
          ),
          b = colDef(
            name = "B",
            align = "right",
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

    output$year_strip <- renderReactable({
      req(input$strip_measure)
      history <- schools_history()
      measure <- input$strip_measure

      history_a <- history[history$role == "A", ]
      history_b <- history[history$role == "B", ]

      if (!achievement_available() &&
          !measure %in% compare_strip_choices_for_level(FALSE)) {
        measure <- "enrolment"
      }

      a_values <- history_a[[measure]][match(ATLAS_YEARS, history_a$year)]
      b_values <- history_b[[measure]][match(ATLAS_YEARS, history_b$year)]

      if (measure == "enrolment") {
        a_status <- history_a$enrolment_status[match(ATLAS_YEARS, history_a$year)]
        b_status <- history_b$enrolment_status[match(ATLAS_YEARS, history_b$year)]
        a_text <- compare_strip_text(a_values, a_status, measure)
        b_text <- compare_strip_text(b_values, b_status, measure)
      } else {
        a_text <- compare_strip_text(a_values, measure = measure)
        b_text <- compare_strip_text(b_values, measure = measure)
      }

      headers <- compare_year_headers(app_state$year, measure)

      strip <- data.frame(
        School = c("A", "B"),
        rbind(a_text, b_text),
        row.names = NULL
      )
      names(strip) <- c("School", headers)

      strip_columns <- list(School = colDef(align = "left", minWidth = 60))
      selected_spot <- match(app_state$year, ATLAS_YEARS)
      for (j in seq_along(headers)) {
        strip_columns[[headers[[j]]]] <- colDef(
          name = headers[[j]],
          align = "center",
          minWidth = 80,
          style = if (identical(j, selected_spot)) {
            list(backgroundColor = ATLAS_PALETTE$highlight, fontWeight = "600")
          } else {
            NULL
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
      req(input$strip_measure)

      if (input$strip_measure == "pct_low_income") {
        return(p(
          class = "atlas-footnote mt-2",
          "* The low-income data source changed in 2022-23, so earlier years are not directly comparable."
        ))
      }

      if (input$strip_measure %in% compare_achievement) {
        return(p(
          class = "atlas-footnote mt-2",
          "2019-20 and 2020-21 repeat the 2018-19 results (no new provincial tests)."
        ))
      }

      NULL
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

    dotpair_plot <- function(measures) {
      req(is.null(problem_message()))
      rows <- compare_rows(measures)

      rows$a <- rows$a * 100
      rows$b <- rows$b * 100
      rows$board <- board_medians(measures) * 100

      rows$y <- rev(seq_len(nrow(rows)))

      rows$b_y <- rows$y
      same <- !is.na(rows$a) & !is.na(rows$b) & rows$a == rows$b
      rows$b_y[same] <- rows$y[same] - 0.15

      ggplot(rows) +
        geom_segment(
          aes(x = a, xend = b, y = y, yend = y),
          colour = ATLAS_PALETTE$border, linewidth = 1.2, na.rm = TRUE
        ) +
        geom_point(
          aes(x = board, y = y),
          colour = ATLAS_PALETTE$ink_muted, shape = 124,
          size = 6, na.rm = TRUE
        ) +
        geom_point(
          aes(x = a, y = y),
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
          subtitle = paste0(
            "A: ", school_a_row()$school_name,
            "     B: ", school_b_row()$school_name,
            "     | ", compare_labels$board_median
          ),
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

    trend_year <- reactiveVal(ATLAS_DEFAULT_YEAR)

    observeEvent(input$open_trends, {
      req(achievement_available())
      trend_year(app_state$year)

      showModal(modalDialog(
        title = compare_labels$trends_title,
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Close"),

        div(
          class = "d-flex flex-wrap align-items-end gap-3",
          selectInput(
            ns("trend_grade"), "Grade",
            choices = c("Grade 3" = "g3", "Grade 6" = "g6"),
            selected = "g6",
            selectize = FALSE
          ),
          selectInput(
            ns("trend_subject"), "Subject",
            choices = c("Reading" = "reading", "Writing" = "writing", "Mathematics" = "math"),
            selected = "math",
            selectize = FALSE
          ),
          checkboxInput(ns("trend_board"), compare_labels$board_median, value = TRUE)
        ),

        plotOutput(ns("trend_plot"), height = "350px", click = ns("trend_click")),
        uiOutput(ns("trend_readout")),
        p(
          class = "atlas-footnote",
          "Click a year on the chart to see both values. Hollow markers and dashed lines: ",
          "2019-20 and 2020-21 had no new provincial tests, so they repeat 2018-19."
        )
      ))
    })

    observeEvent(input$trend_click, {
      clicked <- round(input$trend_click$x)

      if (clicked >= 1 && clicked <= length(ATLAS_YEARS)) {
        trend_year(ATLAS_YEARS[clicked])
      }
    })

    trend_column <- reactive({
      req(input$trend_grade, input$trend_subject)
      paste0("pct_", input$trend_grade, "_", input$trend_subject)
    })

    trend_data <- reactive({
      history <- schools_history()

      rows <- data.frame(
        year_index = match(history$year, ATLAS_YEARS),
        role = history$role,
        value = history[[trend_column()]] * 100,
        carried = history$is_eqao_carried_forward %in% TRUE
      )

      rows$shape_code <- ifelse(
        rows$role == "A",
        ifelse(rows$carried, ATLAS_SHAPES$a_hollow, ATLAS_SHAPES$a_solid),
        ifelse(rows$carried, ATLAS_SHAPES$b_hollow, ATLAS_SHAPES$b_solid)
      )

      rows[!is.na(rows$year_index), ]
    })

    board_trend <- reactive({
      peers <- board_peers()
      column <- trend_column()

      values <- c()
      for (yr in ATLAS_YEARS) {
        values <- c(values, median(peers[[column]][peers$year == yr], na.rm = TRUE) * 100)
      }

      data.frame(year_index = seq_along(ATLAS_YEARS), value = values)
    })

    output$trend_plot <- renderPlot({
      rows <- trend_data()
      req(nrow(rows) > 0)

      pieces <- compare_trend_segments(rows)
      selected_index <- match(trend_year(), ATLAS_YEARS)

      p <- ggplot() +
        annotate(
          "rect",
          xmin = selected_index - 0.4, xmax = selected_index + 0.4,
          ymin = 0, ymax = 100,
          fill = ATLAS_PALETTE$highlight
        ) +
        annotate(
          "text", x = 3.5, y = 4, label = "no new test",
          colour = ATLAS_PALETTE$ink_muted, size = 3.5
        )

      if (isTRUE(input$trend_board)) {
        p <- p +
          geom_line(
            data = board_trend(),
            aes(x = year_index, y = value),
            colour = ATLAS_PALETTE$ink_muted, linetype = "dotted",
            linewidth = 0.9, na.rm = TRUE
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

      p +
        geom_point(
          data = rows,
          aes(x = year_index, y = value, colour = role, shape = shape_code),
          size = 3.5, fill = "white", stroke = 1.2, na.rm = TRUE
        ) +
        scale_colour_manual(
          values = c(A = ATLAS_PALETTE$school_a, B = ATLAS_PALETTE$school_b),
          labels = c(A = "School A", B = "School B")
        ) +
        scale_linetype_identity() +
        scale_shape_identity() +
        scale_x_continuous(breaks = seq_along(ATLAS_YEARS), labels = fmt_year_short(ATLAS_YEARS)) +
        scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
        labs(
          title = unname(ATLAS_MEASURE_LABELS[trend_column()]),
          subtitle = if (isTRUE(input$trend_board)) paste("Dotted line:", compare_labels$board_median) else NULL,
          x = NULL,
          y = "Students meeting the provincial standard"
        ) +
        theme_atlas()
    }, res = 96, alt = paste(
      "Line chart comparing School A and School B achievement results over eight school years.",
      "The horizontal axis is school year and the vertical axis is percent of students",
      "meeting the provincial standard. Hollow markers and dashed segments indicate",
      "results carried forward from a year without a new provincial test."
    ))

    output$trend_readout <- renderUI({
      rows <- trend_data()
      yr_index <- match(trend_year(), ATLAS_YEARS)

      a_val <- rows$value[rows$role == "A" & rows$year_index == yr_index][1]
      b_val <- rows$value[rows$role == "B" & rows$year_index == yr_index][1]
      board_val <- board_trend()$value[yr_index]

      a_text <- if (is.na(a_val)) "Not reported" else paste0(round(a_val), "%")
      b_text <- if (is.na(b_val)) "Not reported" else paste0(round(b_val), "%")
      board_text <- if (is.na(board_val)) "Not reported" else paste0(round(board_val), "%")

      diff_text <- if (is.na(a_val) || is.na(b_val)) {
        "not calculated"
      } else {
        paste0(round(b_val - a_val), " pp")
      }

      p(
        class = "mt-2",
        strong(paste0("Selected year ", fmt_year_short(trend_year()), ": ")),
        span(style = paste0("color:", ATLAS_PALETTE$school_a), paste("A", a_text)),
        " | ",
        span(style = paste0("color:", ATLAS_PALETTE$school_b), paste("B", b_text)),
        " | ",
        paste("Difference (B - A):", diff_text),
        " | ",
        paste("Board median:", board_text)
      )
    })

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
