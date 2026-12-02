# ==============================================================================
# Figure 1: Ontario School Map (Province & Neighbourhood Views)
# Owner: Tanmay
# Stylesheet: www/map.css  |  Cluster JS: www/leaflet_clusters.js
# Standalone test runner: dev/run_mod_map.R
# ==============================================================================
#
# HOW THIS MODULE IS USED
# - app.R shows `mod_map_ui("map")` as the "map" view and calls
#   `mod_map_server("map", app_state, atlas_data)`.
# - app.R already loads www/map.css and www/leaflet_clusters.js for us.
# - This module talks to other views ONLY through `app_state` (R/02_state.R).
#
# DATA WE USE (passed in as `atlas_data`; never read the CSV here)
# - `atlas_data$schools`: one row per school per year (39,072 rows).
#     Columns used by Figure 1: year, year_short, school_number (chr, zero-padded),
#     school_name, board_number, board_name, school_type, school_level,
#     grade_range, municipality, city, latitude, longitude, has_coords (lgl),
#     enrolment (numeric, NA when not reported), enrolment_status,
#     pct_low_income, pct_no_credential (both on a 0-1 scale).
# - `atlas_data$board_medians`: medians by (year, board_number, school_level):
#     median_low_income, median_no_credential, n_schools.
#
# Quick console inspection (run from the repo root, the folder with app.R):
#   library(dplyr); library(scales)
#   source("R/00_config.R"); source("R/01_data_loader.R"); source("R/03_utils_format.R")
#   atlas_data <- load_atlas_data("data")
#   glimpse(atlas_data$schools)
#
# STATUS: Step 1 of 15 (skeleton). The map itself arrives in later steps.
# ==============================================================================


# ------------------------------------------------------------------------------
# UI
# ------------------------------------------------------------------------------
mod_map_ui <- function(id) {
  ns <- NS(id)  # adds the module id ("map") to every input/output id

  # Outer wrapper: base.css styles `.atlas-view`; map.css will style
  # `.atlas-map-shell` (all of our CSS is scoped under this class).
  div(
    class = "atlas-view atlas-map-shell",

    # Temporary placeholder card (replaced by the Leaflet map in Step 3)
    div(
      class = "atlas-card",
      div(class = "atlas-kicker", "Figure 1 / Six Missing Values"),
      h1(class = "atlas-title", "Ontario School Atlas"),
      p(
        class = "atlas-subtitle",
        "Map placeholder: the province and neighbourhood map will appear here."
      ),

      # Small live text that proves the module receives atlas_data and app_state
      uiOutput(ns("placeholder_status"))
    )
  )
}


# ------------------------------------------------------------------------------
# Server
# ------------------------------------------------------------------------------
mod_map_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {

    # Placeholder output: how many schools can be mapped in the shared year.
    # Re-runs automatically whenever app_state$year changes.
    output$placeholder_status <- renderUI({
      year <- app_state$year

      n_mappable <- atlas_data$schools |>
        filter(.data$year == .env$year, .data$has_coords) |>
        nrow()

      p(
        class = "atlas-footnote mt-3 mb-0",
        paste0(
          comma(n_mappable), " schools with coordinates in ",
          fmt_year_short(year), "."
        )
      )
    })
  })
}
