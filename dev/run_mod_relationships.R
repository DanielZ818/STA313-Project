# Standalone runner for Charlie's Figure 3 module (R/mod_relationships.R)
# Run from Project/app_code/: runApp("dev/run_mod_relationships.R")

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
  library(ggiraph)
  library(plotly)
})

root_dir <- if (dir.exists("R")) "." else ".."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/01_data_loader.R"))
source(file.path(root_dir, "R/02_state.R"))
source(file.path(root_dir, "R/03_utils_format.R"))
source(file.path(root_dir, "R/mod_relationships.R"))

addResourcePath("atlas-www", file.path(root_dir, "www"))
atlas_data <- load_atlas_data(file.path(root_dir, "data"))

ui <- page_fillable(
  title = "Dev Runner: Figure 3 (Relationships & Compare Boards)",
  theme = atlas_bs_theme(),
  padding = 0,
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/base.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/relationships.css")
  ),
  mod_relationships_ui("relationships")
)

server <- function(input, output, session) {
  app_state <- init_app_state()
  app_state$active_view <- "relationships"

  mod_relationships_server("relationships", app_state, atlas_data)

  observeEvent(app_state$active_view, {
    if (!identical(app_state$active_view, "relationships")) {
      showNotification(
        paste0("Triggered navigation -> '", app_state$active_view, "'"),
        type = "message"
      )
      app_state$active_view <- "relationships"
    }
  }, ignoreInit = TRUE)
}

shinyApp(ui, server)
