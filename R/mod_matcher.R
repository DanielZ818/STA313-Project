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
# - Selecting a candidate row and clicking "Compare selected school" updates
#   `app_state$school_b_id` (or `school_a_id` when `app_state$change_target == "A"`)
#   and returns to `"compare"`.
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

school_directory_rows <- function(schools, year, exclude_id = NULL) {
  rows <- schools |>
    filter(.data$year == .env$year)

  if (!is.null(exclude_id) && length(exclude_id) == 1L && !is.na(exclude_id) && nzchar(exclude_id)) {
    target_exclude <- as.character(exclude_id)
    rows <- filter(rows, .data$school_number != .env$target_exclude)
  }

  rows |>
    arrange(tolower(.data$school_name), .data$school_number) |>
    transmute(
      school_number = as.character(.data$school_number),
      school_name = .data$school_name,
      board_name = .data$board_name,
      school_type = .data$school_type,
      school_level = .data$school_level,
      grade_range = .data$grade_range,
      enrolment = fmt_enrolment(.data$enrolment, .data$enrolment_status),
      low_income = fmt_pct(.data$pct_low_income),
      parent_no_credential = fmt_pct(.data$pct_no_credential),
      first_language_not_english = fmt_pct(.data$pct_not_english)
    )
}

mod_matcher_ui <- function(id) {
  ns <- NS(id)
  
  div(
    class = "atlas-view atlas-matcher",
    
    div(
      class = "atlas-matcher-header",
      div(
        div(class = "atlas-kicker", "STEP 2 / MATCH A SCHOOL"),
        uiOutput(ns("workflow_title")),
        uiOutput(ns("anchor_subtitle")),
        uiOutput(ns("workflow_guidance"))
      ),
      actionButton(
        ns("back_overview"), HTML("&larr; Back to overview"),
        class = "atlas-btn-ghost"
      )
    ),
    
    uiOutput(ns("workflow"))
  )
}


mod_matcher_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    factor_labels <- ATLAS_MEASURE_SHORT_LABELS[c(
      "pct_low_income", "pct_no_credential", "pct_not_english"
    )]

    directory_rows <- reactive({
      school_directory_rows(
        atlas_data$schools,
        app_state$year,
        exclude_id = app_state$school_b_id
      )
    })

    directory_selected_id <- reactive({
      row <- getReactableState("school_directory", "selected", session = session)
      schools <- directory_rows()
      if (length(row) != 1L || is.na(row) || row < 1L || row > nrow(schools)) {
        return(NULL)
      }
      schools$school_number[[row]]
    })

    output$workflow_title <- renderUI({
      h1(
        class = "atlas-title",
        if (identical(app_state$change_target, "A")) "Choose a source school" else "Find a similar school"
      )
    })

    output$workflow_guidance <- renderUI({
      p(
        class = "atlas-next-step",
        if (identical(app_state$change_target, "A")) {
          tagList(
            tags$strong("First: "), "Search and click any Ontario school below. ",
            tags$strong("Next: "), "Confirm to use it as the source school."
          )
        } else {
          tagList(
            tags$strong("First: "), "Toggle which background factors should match. ",
            tags$strong("Next: "), "Click a school row below and confirm to compare."
          )
        }
      )
    })

    output$workflow <- renderUI({
      if (identical(app_state$change_target, "A")) {
        return(div(
          class = "atlas-card",
          h2(class = "h5 fw-bold", "Available schools"),
          p(
            class = "text-muted",
            paste("Schools for", fmt_year_short(app_state$year),
                  "are listed alphabetically. Search by school, board, type, or level.")
          ),
          uiOutput(ns("directory_status")),
          reactableOutput(ns("school_directory")),
          div(
            class = "mt-3",
            uiOutput(ns("directory_selection_summary")),
            actionButton(
              ns("confirm_directory_school"),
              HTML("Next: Use selected school as source &rarr;"),
              class = "atlas-btn-primary"
            )
          )
        ))
      }

      div(
        class = "atlas-card",
        h2(class = "h5 fw-bold", "What should be similar?"),
        p(
          class = "text-muted",
          "Choose which reported background factors should be similar. Matches use the same board, grade range, and school year."
        ),
        div(
          class = "atlas-matcher-factors",
          shinyWidgets::checkboxGroupButtons(
            inputId = ns("factors"),
            label = NULL,
            choices = setNames(names(factor_labels), unname(factor_labels)),
            selected = c("pct_low_income", "pct_no_credential", "pct_not_english"),
            justified = FALSE,
            checkIcon = list(yes = icon("check"))
          )
        ),
        uiOutput(ns("match_status")),
        reactableOutput(ns("match_table")),
        div(
          class = "mt-3",
          uiOutput(ns("selection_summary")),
          actionButton(
            ns("confirm_match"),
            HTML("Next: Compare selected school &rarr;"),
            class = "atlas-btn-primary"
          )
        ),
        tags$details(
          class = "mt-4",
          tags$summary("How are matches ranked?"),
          p(
            class = "atlas-footnote mt-2",
            paste(
              "Candidates are in the same school board, grade range,",
              "and school year as the reference school.",
              "Average gap is the mean absolute difference across",
              "your selected factors, with equal weight for each factor.",
              "Lower values mean more similar reported backgrounds.",
              "Ties share a rank."
            )
          ),
          p(
            class = "atlas-footnote",
            paste(
              "Differences are candidate minus reference school,",
              "in percentage points (pp).",
              "Schools missing any selected factor are excluded.",
              "Similar backgrounds do not imply equal resources",
              "or school quality."
            )
          )
        )
      )
    })

    output$directory_status <- renderUI({
      n <- nrow(directory_rows())
      p(class = "text-muted mt-3", role = "status", paste(n, "schools available"))
    })

    output$school_directory <- renderReactable({
      rows <- directory_rows()
      reactable(
        rows,
        columns = list(
          school_number = colDef(show = FALSE),
          school_name = colDef(name = "School", minWidth = 185),
          board_name = colDef(name = "School board", minWidth = 145),
          school_type = colDef(name = "Type", minWidth = 78),
          school_level = colDef(name = "Level", minWidth = 94),
          grade_range = colDef(name = "Grades", minWidth = 70),
          enrolment = colDef(name = "Enrolment", minWidth = 88, align = "right"),
          low_income = colDef(name = unname(factor_labels[["pct_low_income"]]), minWidth = 104, align = "right"),
          parent_no_credential = colDef(name = unname(factor_labels[["pct_no_credential"]]), minWidth = 130, align = "right"),
          first_language_not_english = colDef(name = unname(factor_labels[["pct_not_english"]]), minWidth = 126, align = "right")
        ),
        selection = "single",
        onClick = "select",
        searchable = TRUE,
        defaultPageSize = 10,
        showPageSizeOptions = TRUE,
        pageSizeOptions = c(10, 20, 50),
        paginationType = "simple",
        defaultSorted = list(school_name = "asc"),
        highlight = TRUE,
        bordered = FALSE,
        class = "atlas-school-directory",
        theme = reactableTheme(
          color = ATLAS_PALETTE$ink,
          backgroundColor = ATLAS_PALETTE$surface,
          borderColor = ATLAS_PALETTE$border,
          highlightColor = ATLAS_PALETTE$highlight,
          rowSelectedStyle = list(backgroundColor = ATLAS_PALETTE$highlight, fontWeight = "600"),
          style = list(fontFamily = "inherit", fontSize = "14px")
        )
      )
    })

    output$directory_selection_summary <- renderUI({
      id <- directory_selected_id()
      if (is.null(id)) return(p(class = "text-muted", "Select a school to set the source."))
      school <- directory_rows()[match(id, directory_rows()$school_number), ]
      p(strong("Selected source: "), school$school_name)
    })

    observeEvent(input$confirm_directory_school, {
      chosen <- directory_selected_id()
      if (is.null(chosen)) {
        showNotification("Select a school from the list first.", type = "message")
        return()
      }
      if (identical(chosen, app_state$school_b_id)) {
        showNotification("Choose a different school from School B.", type = "message")
        return()
      }

      app_state$school_a_id <- chosen
      navigate_back(app_state, fallback = "compare")
      if (!identical(isolate(app_state$active_view), "compare")) {
        navigate_to(app_state, "compare", record_history = FALSE)
      }
    })
    
    # Keep the opposite school as the reference.
    reference_id <- reactive({
      if (identical(app_state$change_target, "A")) {
        app_state$school_b_id
      } else {
        app_state$school_a_id
      }
    })
    
    reference_row <- reactive({
      get_school_record(
        atlas_data$schools,
        reference_id(),
        app_state$year
      )
    })
    
    selected_factors <- reactive({
      intersect(input$factors, names(factor_labels))
    })
    
    # rank_similar_schools() returns an empty tibble if the another school is 
    # missing one of the chosen factors, so check first and tell user which
    # factor to untick
    problem_message <- reactive({
      ref <- reference_row()
      factors <- selected_factors()
      
      if (nrow(ref) != 1) {
        return("The reference school has no record for this year.")
      }
      if (length(factors) == 0) {
        return("Select at least one background factor.")
      }
      
      missing <- factors[is.na(ref[1, factors])]
      
      if (length(missing) > 0) {
        return(paste0(
          "The reference school has no reported value for: ",
          paste(unname(factor_labels[missing]), collapse = ", "),
          ". Deselect these factors to continue."
        ))
      }
      
      NULL
    })
    
    ranked_matches <- reactive({
      if (!is.null(problem_message())) {
        return(tibble())
      }
      
      rank_similar_schools(
        matching_pool = atlas_data$matching_pool,
        anchor_school_id = reference_id(),
        year = app_state$year,
        factors = selected_factors()
      )
    })
    
    # reactable returns the original data-row index, including
    # when the user searches, sorts or changes pages.
    selected_school_id <- reactive({
      row <- getReactableState(
        "match_table",
        "selected",
        session = session
      )
      matches <- ranked_matches()
      
      if (length(row) != 1 || is.na(row) || row < 1 || row > nrow(matches)) {
        return(NULL)
      }
      
      matches$school_number[[row]]
    })
    
    output$anchor_subtitle <- renderUI({
      if (identical(app_state$change_target, "A")) {
        return(p(
          class = "atlas-subtitle",
          paste("Select a source school for", fmt_year_short(app_state$year),
                "| the other school will stay as your comparison target.")
        ))
      }

      ref <- reference_row()
      
      if (nrow(ref) != 1) {
        return(p(
          class = "atlas-subtitle",
          "Return to Compare and select a reference school."
        ))
      }
      
      p(
        class = "atlas-subtitle",
        paste0(
          "Reference: ", ref$school_name,
          " | ", ref$board_name,
          " | Grades ", ref$grade_range,
          " | ", fmt_year_short(app_state$year)
        )
      )
    })
    
    output$match_status <- renderUI({
      problem <- problem_message()
      
      if (!is.null(problem)) {
        return(div(
          class = "alert alert-info mt-3",
          role = "status",
          problem
        ))
      }
      
      n <- nrow(ranked_matches())
      
      if (n == 0) {
        return(div(
          class = "alert alert-info mt-3",
          role = "status",
          paste(
            "No matching schools have complete data for",
            "the selected factors. Try selecting fewer factors."
          )
        ))
      }
      
      p(
        class = "text-muted mt-3",
        role = "status",
        paste0(
          n, " eligible ",
          if (n == 1) "school" else "schools",
          " | Same board, grade range and year.",
          " Select a row, then click Compare."
        )
      )
    })
    
    output$match_table <- renderReactable({
      matches <- ranked_matches()
      factors <- selected_factors()
      
      if (nrow(matches) == 0) {
        return(NULL)
      }
      
      # Keep all three gap columns in the data and just hide unchecked factors.
      gap_column <- function(label, factor) {
        colDef(
          name = label,
          show = factor %in% factors,
          align = "right",
          minWidth = 140,
          cell = function(value) {
            fmt_pp_diff(value)
          }
        )
      }
      
      reactable(
        matches,
        columns = list(
          rank = colDef(
            name = "Rank",
            width = 65,
            align = "center"
          ),
          school_number = colDef(show = FALSE),
          school_name = colDef(
            name = "School",
            minWidth = 240
          ),
          board_name = colDef(
            name = "School board",
            minWidth = 180
          ),
          grade_range = colDef(show = FALSE),
          diff_low_income = gap_column(
            "Low-income gap", "pct_low_income"
          ),
          diff_no_credential = gap_column(
            "Parent education gap", "pct_no_credential"
          ),
          diff_not_english = gap_column(
            "First-language gap", "pct_not_english"
          ),
          avg_gap = colDef(
            name = "Average gap",
            minWidth = 130,
            align = "right",
            cell = function(value) {
              fmt_pp_diff(value, digits = 1, signed = FALSE)
            }
          )
        ),
        selection = "single",
        onClick = "select",
        defaultSelected = NULL,
        searchable = TRUE,
        defaultPageSize = 10,
        showPageSizeOptions = TRUE,
        pageSizeOptions = c(5, 10, 20),
        paginationType = "simple",
        highlight = TRUE,
        bordered = FALSE,
        striped = FALSE,
        defaultSorted = list(rank = "asc"),
        theme = reactableTheme(
          color = ATLAS_PALETTE$ink,
          backgroundColor = ATLAS_PALETTE$surface,
          borderColor = ATLAS_PALETTE$border,
          highlightColor = ATLAS_PALETTE$highlight,
          rowSelectedStyle = list(
            backgroundColor = ATLAS_PALETTE$highlight,
            fontWeight = "600"
          ),
          style = list(
            fontFamily = "inherit",
            fontSize = "14px"
          )
        )
      )
    })
    
    # Reset row selection when the candidate table updates so an old row index
    # doesn't stay highlighted.
    observeEvent(
      list(
        reference_id(),
        app_state$year,
        input$factors,
        app_state$change_target
      ),
      {
        updateReactable(
          "match_table",
          selected = NA_integer_,
          session = session
        )
      },
      ignoreInit = TRUE
    )
    
    output$selection_summary <- renderUI({
      id <- selected_school_id()
      
      if (is.null(id)) {
        return(p(
          class = "text-muted",
          "No school selected."
        ))
      }
      
      matches <- ranked_matches()
      name <- matches$school_name[
        match(id, matches$school_number)
      ]
      
      p(
        strong("Selected: "),
        name,
        paste0(" | Replace School ", app_state$change_target)
      )
    })
    
    observeEvent(input$confirm_match, {
      chosen <- selected_school_id()
      
      if (is.null(chosen)) {
        showNotification(
          "Select a school from the table first.",
          type = "message"
        )
        return()
      }
      
      if (identical(app_state$change_target, "A")) {
        app_state$school_a_id <- chosen
      } else {
        app_state$school_b_id <- chosen
      }
      
      # Remove the Compare entry pushed when opening the matcher.
      # This prevents repeated matcher visits building stale history.
      navigate_back(app_state, fallback = "compare")
      
      if (!identical(isolate(app_state$active_view), "compare")) {
        navigate_to(
          app_state, "compare",
          record_history = FALSE
        )
      }
    })

    observeEvent(input$back_overview, {
      navigate_back(app_state, fallback = "compare")
    })
  })
}
