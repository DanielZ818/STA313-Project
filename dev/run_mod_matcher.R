# Standalone runner for Joonha's Figure 2C module (R/mod_matcher.R)
# Run from Project/app_code/: runApp("dev/run_mod_matcher.R")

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
  library(reactable)
})

root_dir <- if (dir.exists("R")) "." else ".."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/01_data_loader.R"))
source(file.path(root_dir, "R/02_state.R"))
source(file.path(root_dir, "R/03_utils_format.R"))
source(file.path(root_dir, "R/mod_matcher.R"))

addResourcePath("atlas-www", file.path(root_dir, "www"))
atlas_data <- load_atlas_data(file.path(root_dir, "data"))

ui <- page_fillable(
  title = "Dev Runner: Figure 2C (Similar School Matcher)",
  theme = atlas_bs_theme(),
  padding = 0,
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/base.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/matcher.css")
  ),
  mod_matcher_ui("match")
)

server <- function(input, output, session) {
  app_state <- init_app_state()
  app_state$active_view <- "match"
  app_state$school_a_id <- "004499" # Agincourt Junior Public School
  app_state$change_target <- "B"

  mod_matcher_server("match", app_state, atlas_data)

  observeEvent(app_state$active_view, {
    if (!identical(app_state$active_view, "match")) {
      showNotification(
        paste0("Selected school_b_id = ", app_state$school_b_id, " -> returning to '", app_state$active_view, "'"),
        type = "message"
      )
      app_state$active_view <- "match"
    }
  }, ignoreInit = TRUE)
}

shinyApp(ui, server)
