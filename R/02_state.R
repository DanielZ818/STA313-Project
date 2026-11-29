# Shared reactive state and navigation helpers
# Owned by: Daniel (Framework). Every view module reads and updates `app_state`.

ATLAS_VIEWS <- c("map", "compare", "match", "relationships")

#' Initialize the shared reactive state for a Shiny session
#'
#' @return A `reactiveValues` object shared across all four modules.
init_app_state <- function() {
  reactiveValues(
    active_view   = "map",
    view_history  = character(),
    year          = ATLAS_DEFAULT_YEAR,
    school_a_id   = ATLAS_DEFAULT_SCHOOL_A,
    school_b_id   = ATLAS_DEFAULT_SCHOOL_B,
    change_target = "B",
    map_filters   = list(
      board        = "ALL",
      school_type  = "ALL",
      school_level = "ALL",
      colour_by    = "pct_low_income"
    ),
    rel_context   = list(
      tab         = "explore",
      bg_measure  = "pct_low_income",
      ach_measure = "pct_g3_reading",
      grade       = "3",
      subject     = "reading",
      scope       = "ALL",
      board_a     = ATLAS_DEFAULT_BOARD_A,
      board_b     = ATLAS_DEFAULT_BOARD_B
    )
  )
}

#' Navigate to another view while pushing the current view onto history
#'
#' @param app_state Reactive state from `init_app_state()`.
#' @param target_view One of `"map"`, `"compare"`, `"match"`, `"relationships"`.
#' @param record_history Logical; push current view onto `view_history` when TRUE.
navigate_to <- function(app_state, target_view, record_history = TRUE) {
  stopifnot(target_view %in% ATLAS_VIEWS)
  current <- isolate(app_state$active_view)
  if (isTRUE(record_history) && !identical(current, target_view)) {
    hist <- isolate(app_state$view_history)
    app_state$view_history <- c(hist, current)
  }
  app_state$active_view <- target_view
}

#' Navigate back to the previous view (falls back to `"map"` when stack is empty)
#'
#' @param app_state Reactive state from `init_app_state()`.
#' @param fallback Default view when history is empty.
navigate_back <- function(app_state, fallback = "map") {
  hist <- isolate(app_state$view_history)
  if (length(hist) == 0L) {
    app_state$active_view <- fallback
    return(invisible(fallback))
  }
  prev <- hist[[length(hist)]]
  app_state$view_history <- hist[-length(hist)]
  app_state$active_view <- prev
  invisible(prev)
}

#' Set School A from the map, auto-pick #1 matched School B, and open Compare view
#'
#' @param app_state Reactive state from `init_app_state()`.
#' @param atlas_data Loaded data list from `load_atlas_data()`.
#' @param school_id Character `school_number` for School A.
open_compare_for_school <- function(app_state, atlas_data, school_id) {
  app_state$school_a_id <- as.character(school_id)
  yr <- isolate(app_state$year)

  if (exists("rank_similar_schools", mode = "function")) {
    matches <- rank_similar_schools(
      matching_pool = atlas_data$matching_pool,
      anchor_school_id = app_state$school_a_id,
      year = yr
    )
    if (nrow(matches) > 0L) {
      app_state$school_b_id <- matches$school_number[[1L]]
    }
  }

  navigate_to(app_state, "compare")
}
