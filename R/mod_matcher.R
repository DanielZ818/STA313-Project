# ==============================================================================
# Figure 2C: Find a Similar School (Community Background Matcher)
# Owner: Joonha
# Stylesheet: www/matcher.css
# Standalone test runner: dev/run_mod_matcher.R
# ==============================================================================
#
# DATA YOU CAN USE (passed in via `atlas_data`):
# - `atlas_data$matching_pool`: 39,072 rows slimmed for fast matching
#     Columns:
#       year, year_short, school_number (chr), school_name,
#       board_number, board_name, school_type, school_level, grade_range,
#       enrolment, enrolment_status,
#       pct_low_income, pct_no_credential, pct_not_english
# - Helper already provided below: `rank_similar_schools(matching_pool, anchor_id, year, factors)`
#     Returns candidate matches in the same board, grade_range, and year, with
#     `rank` (ties share rank via min_rank), `diff_*`, and `avg_gap`.
#
# Quick console inspection (run from Project/app_code/):
#   library(dplyr); source("R/00_config.R"); source("R/01_data_loader.R"); source("R/mod_matcher.R")
#   atlas_data <- load_atlas_data("data")
#   glimpse(atlas_data$matching_pool)
#   head(atlas_data$matching_pool, 10)
#   rank_similar_schools(atlas_data$matching_pool, "004499", "2024-2025") |> head()
#
# STYLE HINTS (keep consistent with report.pdf & STYLE_GUIDE.md):
# - Wrap view in `div(class = "atlas-view", ...)`.
# - Factor toggles (Marker 9): style checkboxes/buttons as `.atlas-toggle-pill`
#   and `.is-selected` (teal #206B62 fill with white text when active).
# - Ranked table: build with `reactable()` inside `.atlas-card`.
#   Highlight hovered/selected rows with `ATLAS_PALETTE$highlight` (#E8F0EA).
#   Show differences as signed pp (`fmt_pp_diff(..., digits = 0)`), average gap
#   as unsigned 1-decimal pp (`fmt_pp_diff(..., digits = 1, signed = FALSE)`),
#   and ties sharing the same rank (`min_rank()`).
# - Clicking a candidate row updates `app_state$school_b_id` (or `school_a_id`
#   when `app_state$change_target == "A"`) and returns to `"compare"`.
# ==============================================================================

#' Rank candidate schools with similar community backgrounds (equal weights)
#'
#' Matches candidates in the same board, grade range, and school year as the
#' anchor school. Schools missing any selected factor are excluded. Ties share
#' the same rank via `min_rank()`.
#'
#' @param matching_pool Data frame (`atlas_data$matching_pool`).
#' @param anchor_school_id Character `school_number` of the anchor school.
#' @param year Character school year (e.g., `"2024-2025"`).
#' @param factors Character vector among `"pct_low_income"`,
#'   `"pct_no_credential"`, `"pct_not_english"`.
#' @return Tibble ranked by `avg_gap` ascending, with signed per-factor gaps.
rank_similar_schools <- function(
    matching_pool,
    anchor_school_id,
    year,
    factors = c("pct_low_income", "pct_no_credential", "pct_not_english")) {
  allowed <- c("pct_low_income", "pct_no_credential", "pct_not_english")
  factors <- intersect(factors, allowed)
  if (length(factors) == 0L) {
    return(tibble())
  }

  target_school <- as.character(anchor_school_id)
  target_year <- as.character(year)

  anchor <- matching_pool |>
    filter(
      .data$school_number == .env$target_school,
      .data$year == .env$target_year
    ) |>
    slice_head(n = 1L)

  if (nrow(anchor) == 0L) {
    return(tibble())
  }

  candidates <- matching_pool |>
    filter(
      .data$year == anchor$year,
      .data$board_number == anchor$board_number,
      .data$grade_range == anchor$grade_range,
      .data$school_number != anchor$school_number
    )

  # Exclude candidates missing any selected factor (if anchor itself has it)
  for (f in factors) {
    if (is.na(anchor[[f]])) {
      return(tibble())
    }
    candidates <- filter(candidates, !is.na(.data[[f]]))
  }

  if (nrow(candidates) == 0L) {
    return(tibble())
  }

  diff_matrix <- vapply(
    factors,
    function(f) candidates[[f]] - anchor[[f]],
    numeric(nrow(candidates))
  )
  if (is.null(dim(diff_matrix))) {
    diff_matrix <- matrix(diff_matrix, ncol = length(factors))
  }

  candidates |>
    mutate(
      diff_low_income = .data$pct_low_income - anchor$pct_low_income,
      diff_no_credential = .data$pct_no_credential - anchor$pct_no_credential,
      diff_not_english = .data$pct_not_english - anchor$pct_not_english,
      avg_gap = rowMeans(abs(diff_matrix)),
      rank = min_rank(round(.data$avg_gap, 6))
    ) |>
    arrange(.data$rank, .data$school_name) |>
    select(
      "rank", "school_number", "school_name", "board_name", "grade_range",
      "diff_low_income", "diff_no_credential", "diff_not_english", "avg_gap"
    )
}

mod_matcher_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "atlas-view",
    div(
      class = "d-flex justify-content-between align-items-start flex-wrap gap-2 mb-3",
      div(
        div(class = "atlas-kicker", "FIGURE 2C / CHANGE COMPARISON SCHOOL"),
        h1(class = "atlas-title", "Find a similar school"),
        uiOutput(ns("anchor_subtitle"))
      ),
      actionButton(ns("back_overview"), "\u2190 Back to overview", class = "atlas-btn-ghost")
    ),

    div(
      class = "atlas-card",
      # TODO(Joonha - UI 1): Add Marker 9 factor toggle pills here (e.g.
      #   `checkboxGroupButtons` or custom `.atlas-toggle-pill` buttons)
      #   for: "Low-income share", "Parents without credentials", "First language not English".

      # TODO(Joonha - UI 2): Replace `tableOutput(ns("stub_matches"))` with
      #   `reactableOutput(ns("match_table"))` so clicking any row selects it.

      div(
        class = "atlas-todo-slot mb-3",
        strong("Stub (Joonha): "),
        "Add the 3 factor toggle pills (Marker 9) and replace the static preview below with an interactive ",
        "`reactable()` where clicking a row picks the match and returns to Compare."
      ),
      tableOutput(ns("stub_matches")),
      div(
        class = "mt-3",
        actionButton(
          ns("pick_top_match"),
          "Use #1 match & return to Compare",
          class = "atlas-btn-primary"
        )
      ),

      # TODO: remove this <details> data preview once you build Figure 2C
      tags$details(
        class = "mt-3",
        tags$summary(
          class = "small fw-semibold text-muted",
          style = "cursor: pointer;",
          "Sample data preview: head(matching_pool) in anchor board/year"
        ),
        div(
          class = "mt-2",
          tableOutput(ns("preview_pool"))
        )
      ),

      p(
        class = "atlas-footnote mt-3 mb-0",
        "Differences are candidate minus anchor school in percentage points (pp). Ties share a rank."
      )
    )
  )
}

mod_matcher_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {
    # When replacing B, anchor is A; when replacing A, anchor is B
    reference_id <- reactive({
      if (identical(app_state$change_target, "A")) app_state$school_b_id else app_state$school_a_id
    })

    # TODO(Joonha - Server 1): Pass user-selected `factors` from Marker 9 toggles
    #   into `rank_similar_schools(...)` below (guard against 0 factors selected).
    ranked_matches <- reactive({
      rank_similar_schools(
        matching_pool = atlas_data$matching_pool,
        anchor_school_id = reference_id(),
        year = app_state$year
      )
    })

    # TODO(Joonha - Server 2): Render `output$match_table <- renderReactable(...)`
    #   with `onClick = JS(...)` sending the clicked `school_number` to Shiny
    #   (e.g. `Shiny.setInputValue(ns('selected_match_id'), rowInfo.values.school_number, {priority: 'event'})`).

    # TODO(Joonha - Server 3): Observe `input$selected_match_id` to update
    #   `app_state$school_b_id` (or `school_a_id`) and call `navigate_to(app_state, "compare", record_history = FALSE)`.

    output$anchor_subtitle <- renderUI({
      ref <- get_school_record(atlas_data$schools, reference_id(), app_state$year)
      if (nrow(ref) == 0L) {
        return(p(class = "atlas-subtitle", "Select factors to find a matching school."))
      }
      p(
        class = "atlas-subtitle",
        paste0(
          "Compare backgrounds with ", ref$school_name, " (",
          ref$board_name, " / Grades ", ref$grade_range, " / ", fmt_year_short(app_state$year), ")."
        )
      )
    })

    output$stub_matches <- renderTable({
      df <- ranked_matches()
      if (nrow(df) == 0L) {
        return(data.frame(Message = "No matching candidates with complete factor values."))
      }
      df |>
        slice_head(n = 5L) |>
        transmute(
          Rank = .data$rank,
          `Closest matches` = .data$school_name,
          `Low income` = fmt_pp_diff(.data$diff_low_income),
          `No credentials` = fmt_pp_diff(.data$diff_no_credential),
          `Non-English` = fmt_pp_diff(.data$diff_not_english),
          `Average gap` = fmt_pp_diff(.data$avg_gap, digits = 1L, signed = FALSE)
        )
    })

    # TODO: remove preview output when replacing stub
    output$preview_pool <- renderTable({
      ref <- get_school_record(atlas_data$schools, reference_id(), app_state$year)
      pool <- atlas_data$matching_pool |>
        filter(.data$year == app_state$year)
      if (nrow(ref) == 1L) {
        pool <- filter(pool, .data$board_number == ref$board_number)
      }
      pool |>
        select(
          "school_number", "school_name", "grade_range",
          "pct_low_income", "pct_no_credential", "pct_not_english"
        ) |>
        head(5L)
    })

    observeEvent(input$pick_top_match, {
      df <- ranked_matches()
      if (nrow(df) > 0L) {
        chosen <- df$school_number[[1L]]
        if (identical(app_state$change_target, "A")) {
          app_state$school_a_id <- chosen
        } else {
          app_state$school_b_id <- chosen
        }
      }
      navigate_to(app_state, "compare", record_history = FALSE)
    })

    observeEvent(input$back_overview, {
      navigate_back(app_state, fallback = "compare")
    })
  })
}
