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
# Quick console inspection (run from Project/app_code/):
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
# - In Figure 3B (`Compare boards`), show Board A (teal `ATLAS_PALETTE$school_a`)
#   and Board B (rust `ATLAS_PALETTE$school_b`) side by side with shared axes,
#   and include the footnote: "differences do not establish a board effect."
# - Clickable school points (Marker 12) can use `ggiraph` or `plotly`.
# ==============================================================================

mod_relationships_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "atlas-view",
    div(
      class = "d-flex justify-content-between align-items-start flex-wrap gap-2 mb-3",
      div(
        div(class = "atlas-kicker", "FIGURE 3A / ONTARIO SCHOOL ATLAS"),
        h1(class = "atlas-title", "Explore relationships across schools"),
        p(
          class = "atlas-subtitle",
          "Do schools with similar backgrounds report similar achievement?"
        )
      ),
      actionButton(ns("back_btn"), "\u2190 Back", class = "atlas-btn-ghost")
    ),

    # TODO(Charlie - UI 1): Wire these tabs (Marker 10) to switch between Figure 3A
    #   ("Explore relationships") and Figure 3B ("Compare boards").
    div(
      class = "d-flex flex-wrap gap-2 mb-3",
      span(class = "atlas-pill-tab is-active", "Explore relationships"),
      span(class = "atlas-pill-tab", "Compare boards")
    ),

    # TODO(Charlie - UI 2): Add Marker 11 filter bar inside `.atlas-panel` here:
    #   Background measure, Achievement measure (or Grade + Subject), School year,
    #   and Geographic scope (for 3A) or Board A & Board B dropdowns (for 3B).

    div(
      class = "atlas-card",
      # TODO(Charlie - UI 3): Replace stub below with `girafeOutput()` or
      #   `plotlyOutput()` + dynamic denominator title ("All Ontario, N schools")
      #   and clicked-school detail readout (Marker 12).
      div(
        class = "atlas-todo-slot mb-3",
        strong("Stub (Charlie): "),
        "Add the Marker 11 filter bar and interactive scatterplots (`ggiraph` or `plotly`) ",
        "for Figure 3A (single scope + OLS line) and Figure 3B (side-by-side Board A teal vs Board B rust)."
      ),
      uiOutput(ns("stub_summary")),

      # TODO: remove this <details> data preview once you build Figure 3A/3B
      tags$details(
        class = "mt-3",
        tags$summary(
          class = "small fw-semibold text-muted",
          style = "cursor: pointer;",
          "Sample data preview: head() of atlas_data$elementary (active year, non-missing)"
        ),
        div(
          class = "mt-2",
          tableOutput(ns("preview_elementary"))
        )
      ),

      p(
        class = "atlas-footnote mt-3 mb-0",
        "Source: Ontario school information and student demographics (Elementary scope). Schools missing either value are excluded."
      )
    )
  )
}

mod_relationships_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {
    # Sample reactive showing how to filter `atlas_data$elementary` and drop NAs for selected X & Y
    scatter_df <- reactive({
      atlas_data$elementary |>
        filter(
          .data$year == app_state$year,
          !is.na(.data$pct_low_income),
          !is.na(.data$pct_g3_reading)
        )
    })

    # TODO(Charlie - Server 1): Parameterize `scatter_df()` by user-chosen background column,
    #   achievement column (Grade + Subject), School year, and Geographic scope / Boards A & B.

    # TODO(Charlie - Server 2): Render Figure 3A scatterplot using `+ theme_atlas()`,
    #   `geom_point_interactive(..., alpha = 0.45)`, and `geom_smooth(method = "lm", se = FALSE)`.
    #   Display exact denominator count (`nrow(scatter_df())`) in the plot title/subtitle.

    # TODO(Charlie - Server 3): For Figure 3B (`Compare boards`), render Board A (`ATLAS_PALETTE$school_a`)
    #   and Board B (`ATLAS_PALETTE$school_b`) side by side with shared 0-100% axes (`coord_cartesian`).

    output$stub_summary <- renderUI({
      df_valid <- scatter_df()

      div(
        class = "atlas-panel",
        div(
          class = "fw-semibold",
          paste0(
            "Default view check (", fmt_year_short(app_state$year), "): ",
            comma(nrow(df_valid)),
            " Elementary schools with both Low-income share and Grade 3 Reading reported."
          )
        ),
        tags$small(
          class = "text-muted",
          paste(
            "Default Compare Boards: Board A =", app_state$rel_context$board_a,
            "| Board B =", app_state$rel_context$board_b
          )
        )
      )
    })

    # TODO: remove preview output when replacing stub
    output$preview_elementary <- renderTable({
      scatter_df() |>
        select(
          "school_number", "school_name", "board_name",
          "pct_low_income", "pct_no_credential",
          "pct_g3_reading", "pct_g6_math"
        ) |>
        head(5L)
    })

    observeEvent(input$back_btn, {
      navigate_back(app_state, fallback = "compare")
    })
  })
}
