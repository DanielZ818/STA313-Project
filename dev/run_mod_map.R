# Standalone runner for Tanmay's Figure 1 module (R/mod_map.R)
# Run from the repo root (the folder with app.R): shiny::runApp("dev/run_mod_map.R")
# Loads the same data, shared state and stylesheets as app.R, but shows only the map view.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(tibble)
  library(scales)
  library(htmltools)
  library(ggplot2)
  library(leaflet)
  library(shinyWidgets)
})

root_dir <- if (dir.exists("R")) "." else ".."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/01_data_loader.R"))
source(file.path(root_dir, "R/02_state.R"))
source(file.path(root_dir, "R/03_utils_format.R"))
source(file.path(root_dir, "R/mod_map.R"))

addResourcePath("atlas-www", file.path(root_dir, "www"))
atlas_data <- load_atlas_data(file.path(root_dir, "data"))

ui <- page_fillable(
  title = "Dev Runner: Figure 1 (Map)",
  theme = atlas_bs_theme(),
  padding = 0,
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/base.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/map.css"),
    tags$script(src = "atlas-www/leaflet_clusters.js")
  ),
  mod_map_ui("map")
)

server <- function(input, output, session) {
  app_state <- init_app_state()
  mod_map_server("map", app_state, atlas_data)

  observeEvent(app_state$active_view, {
    if (!identical(app_state$active_view, "map")) {
      showNotification(
        paste0(
          "Triggered navigation -> '", app_state$active_view,
          "' (school_a_id = ", app_state$school_a_id, ")"
        ),
        type = "message"
      )
      app_state$active_view <- "map"
    }
  }, ignoreInit = TRUE)
}

shinyApp(ui, server)
