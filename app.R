# ==============================================================================
# Ontario School Atlas — Main Shiny Entry Point
# Owned by: Daniel (Framework & Integration)
#
# Shiny automatically sources all files in R/ alphabetically (00_config.R ->
# 01_data_loader.R -> 02_state.R -> 03_utils_format.R -> mod_*.R) before
# executing app.R. Keep explicit library() calls below so Posit Connect Cloud
# (rsconnect::writeManifest) detects every package dependency.
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(tibble)
  library(scales)
  library(htmltools)
  library(leaflet)
  library(shinyWidgets)
  library(ggplot2)
  library(ggiraph)
  library(plotly)
  library(reactable)
})

atlas_data <- load_atlas_data("data")

ui <- page_fillable(
  title = "Ontario School Atlas",
  theme = atlas_bs_theme(),
  padding = 0,
  gap = 0,
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "base.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "map.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "compare_trends.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "matcher.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "relationships.css"),
    tags$script(src = "leaflet_clusters.js"),
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('atlas-active-nav', function(activeKey) {
         document.querySelectorAll('.atlas-nav-btn').forEach(function(el) {
           el.classList.toggle('is-active', el.dataset.nav === activeKey);
         });
       });"
    ))
  ),

  # Subtle top navigation bar (always visible alongside in-view buttons)
  tags$header(
    class = "atlas-topbar",
    div(
      class = "atlas-topbar-inner",
      div(
        class = "atlas-brand",
        span(class = "atlas-brand-title", "Ontario School Atlas"),
        span(class = "atlas-brand-tag", "Six Missing Values")
      ),
      tags$nav(
        class = "atlas-topbar-nav",
        `aria-label` = "Primary views",
        actionButton(
          "nav_map", "1. Find",
          class = "atlas-nav-btn is-active", `data-nav` = "map"
        ),
        actionButton(
          "nav_compare", "2. Compare",
          class = "atlas-nav-btn", `data-nav` = "compare"
        ),
        actionButton(
          "nav_relationships", "3. Explore",
          class = "atlas-nav-btn", `data-nav` = "relationships"
        )
      )
    )
  ),

  # Hidden view switcher controlled by app_state$active_view
  navset_hidden(
    id = "main_nav",
    selected = "map",
    nav_panel_hidden("map", mod_map_ui("map")),
    nav_panel_hidden("compare", mod_compare_trends_ui("compare")),
    nav_panel_hidden("match", mod_matcher_ui("match")),
    nav_panel_hidden("relationships", mod_relationships_ui("relationships"))
  )
)

server <- function(input, output, session) {
  app_state <- init_app_state()

  # Topbar navigation buttons -> app_state
  observeEvent(input$nav_map, {
    navigate_to(app_state, "map")
  })
  observeEvent(input$nav_compare, {
    navigate_to(app_state, "compare")
  })
  observeEvent(input$nav_relationships, {
    navigate_to(app_state, "relationships")
  })

  # Keep hidden navset & topbar highlight synced with app_state$active_view
  observeEvent(app_state$active_view, {
    view <- app_state$active_view
    nav_select("main_nav", selected = view, session = session)
    nav_key <- if (identical(view, "match")) "compare" else view
    session$sendCustomMessage("atlas-active-nav", nav_key)
  })

  # Wire feature modules (each shares app_state + read-only atlas_data)
  mod_map_server("map", app_state, atlas_data)
  mod_compare_trends_server("compare", app_state, atlas_data)
  mod_matcher_server("match", app_state, atlas_data)
  mod_relationships_server("relationships", app_state, atlas_data)
}

shinyApp(ui, server)
