# Standalone runner for Layla's Figures 2A & 2B module (R/mod_compare_trends.R)
# Run from Project/app_code/: runApp("dev/run_mod_compare_trends.R")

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
})

root_dir <- if (dir.exists("R")) "." else ".."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/01_data_loader.R"))
source(file.path(root_dir, "R/02_state.R"))
source(file.path(root_dir, "R/03_utils_format.R"))
source(file.path(root_dir, "R/mod_compare_trends.R"))

addResourcePath("atlas-www", file.path(root_dir, "www"))
atlas_data <- load_atlas_data(file.path(root_dir, "data"))

ui <- page_fillable(
  title = "Dev Runner: Figures 2A & 2B (Compare & Trends)",
  theme = atlas_bs_theme(),
  padding = 0,
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/base.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "atlas-www/compare_trends.css")
  ),
  mod_compare_trends_ui("compare")
)

server <- function(input, output, session) {
  app_state <- init_app_state()
  app_state$active_view <- "compare"
  app_state$school_a_id <- "004499" # Agincourt Junior Public School
  app_state$school_b_id <- "403075" # North Agincourt Junior Public School

  mod_compare_trends_server("compare", app_state, atlas_data)

  observeEvent(app_state$active_view, {
    if (!identical(app_state$active_view, "compare")) {
      showNotification(
        paste0("Triggered navigation -> '", app_state$active_view, "' (target = ", app_state$change_target, ")"),
        type = "message"
      )
      app_state$active_view <- "compare"
    }
  }, ignoreInit = TRUE)
}

shinyApp(ui, server)
