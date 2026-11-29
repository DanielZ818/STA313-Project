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

mod_compare_trends_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "atlas-view",
    div(
      class = "d-flex justify-content-between align-items-start flex-wrap gap-2 mb-3",
      div(
        div(class = "atlas-kicker", "FIGURE 2A / ONTARIO SCHOOL ATLAS"),
        h1(class = "atlas-title", "Compare two schools"),
        p(
          class = "atlas-subtitle",
          "Start with their communities, then compare results for the same grade and year."
        )
      ),
      actionButton(ns("back_to_map"), "\u2190 Back to map", class = "atlas-btn-ghost")
    ),

    # Side-by-side A / B header cards
    uiOutput(ns("school_cards")),

    # TODO(Layla - UI 1): Wire these 3 pills (Overview / Student background / Achievement)
    #   plus a Year selector (`selectInput` synced to `app_state$year`) to switch sub-panels.
    div(
      class = "d-flex flex-wrap justify-content-between align-items-center gap-2 my-3",
      div(
        class = "d-flex flex-wrap gap-2",
        span(class = "atlas-pill-tab is-active", "Overview"),
        span(class = "atlas-pill-tab", "Student background"),
        span(class = "atlas-pill-tab", "Achievement")
      ),
      div(
        class = "d-flex flex-wrap gap-2",
        actionButton(ns("open_trends"), "Explore trends \u2192", class = "atlas-btn-primary"),
        actionButton(ns("open_relationships"), "Explore relationship \u2192", class = "atlas-btn-primary")
      )
    ),

    div(
      class = "atlas-card",
      # TODO(Layla - UI 2): Replace stub slot with dynamic sub-tab content:
      #   - Overview: 2 compact tables (Background & Support Services; Achievement by Grade & Subject)
      #     + auto-generated largest-gap sentence + bottom 8-year Trends Across School Years strip.
      #   - Student background: `girafeOutput(ns("bg_dotpair"))` (0-25%+ common axis, A/B gap line).
      #   - Achievement: `girafeOutput(ns("ach_dotpair"))` (same dot-pair layout by subject).
      div(
        class = "atlas-todo-slot",
        strong("Stub (Layla): "),
        "Replace this slot with the Overview tables + enrolment strip, Student background dot-pair chart, ",
        "Achievement dot-pair chart, and Figure 2B trends modal (`open_trends`)."
      ),

      # TODO: remove this <details> data preview once you build Figure 2A/2B
      tags$details(
        class = "mt-3",
        tags$summary(
          class = "small fw-semibold text-muted",
          style = "cursor: pointer;",
          "Sample data preview: head() of 8-year history for School A & School B"
        ),
        div(
          class = "mt-2",
          tableOutput(ns("preview_history"))
        )
      ),

      p(
        class = "atlas-footnote mt-3 mb-0",
        "pp = percentage points. \u2022 Compare like grades and assessments; unavailable results appear as \"No data.\""
      )
    )
  )
}

mod_compare_trends_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Sample reactives showing how to pull single-year and 8-year records for A & B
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

    # TODO(Layla - Server 1): Build Overview tables using `school_a_row()`, `school_b_row()`,
    #   `fmt_pct()`, `fmt_pp_diff()`, and `fmt_enrolment()`. Compute the largest achievement
    #   gap sentence from Grade 3 & Grade 6 Reading/Writing/Math differences.

    # TODO(Layla - Server 2): Build the 8-year bottom strip (`schools_history()`) with a
    #   Measure selector (Enrolment / Background / Achievement), shading `app_state$year`
    #   with `var(--atlas-highlight)` and flagging `is_low_income_break` (2022-23).

    # TODO(Layla - Server 3): Render dot-pair charts (`renderGirafe`) for Student
    #   background and Achievement using `+ theme_atlas()` and `ATLAS_PALETTE` / `ATLAS_SHAPES`.
    #   When A == B, nudge B slightly vertically so both markers remain visible.

    # TODO(Layla - Server 4): Inside `observeEvent(input$open_trends, ...)`, render Figure 2B
    #   using `schools_history()` with fixed 0-100% y-axis, hollow points + dashed lines where
    #   `is_eqao_carried_forward == TRUE`, and interactive click readout for selected year.

    output$school_cards <- renderUI({
      rec_a <- school_a_row()
      rec_b <- school_b_row()

      make_card <- function(rec, role_tag, role_label, card_class, btn_id) {
        name <- if (nrow(rec) == 1L) rec$school_name else "Select a school"
        meta <- if (nrow(rec) == 1L) {
          paste0(
            rec$board_name, " \u00b7 ", rec$school_type, " \u00b7 Grades: ",
            rec$grade_range, " \u00b7 ", fmt_enrolment(rec$enrolment, rec$enrolment_status), " students"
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
            actionButton(ns(btn_id), "Change \u2304", class = "atlas-btn-ghost btn-sm")
          )
        )
      }

      div(
        class = "atlas-compare-grid",
        make_card(rec_a, "A", "FROM THE MAP", "atlas-school-a", "change_a"),
        make_card(rec_b, "B", "COMPARISON SCHOOL", "atlas-school-b", "change_b")
      )
    })

    # TODO: remove preview output when replacing stub
    output$preview_history <- renderTable({
      schools_history() |>
        select(
          "year_short", "role", "school_name", "enrolment",
          "pct_low_income", "pct_no_credential",
          "pct_g3_reading", "pct_g6_math",
          "is_eqao_carried_forward", "is_low_income_break"
        ) |>
        head(8L)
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

    observeEvent(input$open_trends, {
      showModal(
        modalDialog(
          title = "Achievement trends (Figure 2B stub)",
          size = "l",
          easyClose = TRUE,
          footer = modalButton("Close"),
          # TODO(Layla - UI 3): Replace this stub with Grade + Subject selectors,
          #   `girafeOutput(ns("trend_plot"))`, and selected-year A/B/Diff readout.
          div(
            class = "atlas-todo-slot",
            strong("TODO (Layla): "),
            "Render Figure 2B line chart here with Grade & Subject selectors, fixed 0-100% y-axis, ",
            "hollow points + dashed lines for 2019-20/2020-21 (`is_eqao_carried_forward`), and clickable year readout."
          )
        )
      )
    })

    observeEvent(input$open_relationships, {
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
