# ==============================================================================
# Figure 1: Ontario School Map (Province & Neighbourhood Views)
# Owner: Tanmay
# Stylesheet: www/map.css  |  Cluster JS: www/leaflet_clusters.js
# Standalone test runner: dev/run_mod_map.R
# ==============================================================================
#
# DATA YOU CAN USE (passed in via `atlas_data`):
# - `atlas_data$schools`: all 39,072 school-year rows (Elementary + Secondary)
#     Key map/filter columns:
#       year, year_short, school_number (chr, zero-padded), school_name,
#       board_number, board_name, school_type, school_level, grade_range,
#       municipality, city, latitude, longitude, has_coords (lgl),
#       enrolment, enrolment_status, pct_low_income, pct_no_credential
# - `atlas_data$board_medians`: 1,237 rows keyed by (year, board_number, school_level)
#     Key columns:
#       median_low_income, median_no_credential, n_schools
#
# Quick console inspection (run from Project/app_code/):
#   library(dplyr); source("R/00_config.R"); source("R/01_data_loader.R")
#   atlas_data <- load_atlas_data("data")
#   glimpse(atlas_data$schools)
#   head(atlas_data$board_medians, 10)
#   atlas_data$schools |>
#     filter(year == "2024-2025", has_coords) |>
#     select(school_number, school_name, school_level, latitude, longitude, pct_low_income) |>
#     head()
#
# STYLE HINTS (keep consistent with report.pdf & STYLE_GUIDE.md):
# - Wrap the view in `div(class = "atlas-view atlas-map-shell", ...)`.
# - Use `.atlas-panel` for floating translucent cards (filters, info box,
#   detail card, bottom year timeline) and `.atlas-kicker` / `.atlas-title`.
# - Map base colours: `ATLAS_PALETTE$map_ontario` (#FAF8E9),
#   `ATLAS_PALETTE$map_neighbor` (#E0E7DC), `ATLAS_PALETTE$map_water` (#B9DCE2).
# - 4 discrete teal bins (`bin_background_share()`): `ATLAS_PALETTE$bins`
#   (<5% #ACC5BA, 5-10% #52877B, 10-20% #286D64, >=20% #203F3B),
#   missing = `ATLAS_PALETTE$missing` (#9FB1A8).
# - Update markers via `leafletProxy(ns("map"))` + custom cluster icon
#   (`window.atlasClusterIcon` in `www/leaflet_clusters.js`) so year/filter
#   toggles never redraw the base map.
# - Primary CTA button in the detail card uses class `"atlas-btn-primary"`.
# ==============================================================================

mod_map_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "atlas-view atlas-map-shell",
    div(
      class = "atlas-card",
      div(class = "atlas-kicker", "FIGURE 1 / ONTARIO SCHOOL ATLAS"),
      h1(class = "atlas-title", "Ontario School Atlas"),
      p(
        class = "atlas-subtitle",
        "Find a school on the map, inspect its community context against board medians, then compare."
      ),

      # TODO(Tanmay - UI 1): Full-bleed Leaflet map container
      #   Replace this stub block with `leafletOutput(ns("map"), height = "78vh")`
      #   and wrap floating panels inside `.atlas-map-shell` (position: relative in www/map.css).

      # TODO(Tanmay - UI 2): Floating left filter & legend panel (Marker 1)
      #   - Search school (`selectizeInput`), School board, School type, School level
      #   - Background colour toggle (`pct_low_income` vs `pct_no_credential`)
      #   - 4-bin map key + "No reported value" grey swatch (`ATLAS_PALETTE$missing`)

      # TODO(Tanmay - UI 3): Selected-school detail card + Zoom button (Marker 3 & 4)
      #   - School name, board, type, level, `fmt_enrolment()`, and 2-row table vs `board_medians`
      #   - Keep the "Compare with another school ->" button (`ns("go_compare")`)

      # TODO(Tanmay - UI 4): Bottom school-year timeline (Marker 2)
      #   - 8 evenly spaced points (`ATLAS_YEARS`) updating `app_state$year`

      div(
        class = "atlas-todo-slot mt-3",
        strong("Stub (Tanmay): "),
        "Use the temporary controls below to test `app_state` handoff, and inspect the sample data preview."
      ),

      div(
        class = "d-flex flex-wrap align-items-end gap-3 mt-3",
        div(
          style = "min-width: 280px;",
          selectizeInput(
            ns("demo_school_pick"),
            label = "Selected school (stub selector -> app_state$school_a_id)",
            choices = NULL
          )
        ),
        div(
          style = "min-width: 180px;",
          selectInput(
            ns("demo_year_pick"),
            label = "School year (-> app_state$year)",
            choices = setNames(ATLAS_YEARS, ATLAS_YEAR_LABELS),
            selected = ATLAS_DEFAULT_YEAR
          )
        ),
        actionButton(
          ns("go_compare"),
          label = "Compare with another school \u2192",
          class = "atlas-btn-primary"
        )
      ),

      uiOutput(ns("stub_status")),

      # TODO: remove this <details> data preview once you build Figure 1
      tags$details(
        class = "mt-3",
        tags$summary(
          class = "small fw-semibold text-muted",
          style = "cursor: pointer;",
          "Sample data preview: head(schools) & head(board_medians)"
        ),
        div(
          class = "mt-2",
          tags$small(class = "text-muted d-block mb-1", "Mapped rows from atlas_data$schools (active year):"),
          tableOutput(ns("preview_schools")),
          tags$small(class = "text-muted d-block mt-2 mb-1", "Rows from atlas_data$board_medians (active year):"),
          tableOutput(ns("preview_board_medians"))
        )
      ),

      p(
        class = "atlas-footnote mt-3 mb-0",
        "Style tokens: ATLAS_PALETTE$bins, ATLAS_PALETTE$missing, www/map.css, www/leaflet_clusters.js"
      )
    )
  )
}

mod_map_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {
    # TODO(Tanmay - Server 1): Build a reactive `filtered_schools()` from `atlas_data$schools`
    #   Example query:
    #   filtered_schools <- reactive({
    #     df <- atlas_data$schools |>
    #       filter(.data$year == app_state$year, .data$has_coords)
    #     # Apply board, school_type, and school_level filters here
    #     df |> mutate(share_bin = bin_background_share(.data[[colour_col]]))
    #   })

    # TODO(Tanmay - Server 2): Render base Leaflet map once via `renderLeaflet()`
    #   centered on Ontario, with muted base tiles/polygons (`ATLAS_PALETTE$map_*`).

    # TODO(Tanmay - Server 3): Use `leafletProxy("map", data = filtered_schools())`
    #   in an `observe()` to update clustered markers + `window.atlasClusterIcon`
    #   (pass `shareValue = ~pct_low_income` in `markerOptions`) without redrawing the base map.

    # TODO(Tanmay - Server 4): Handle `observeEvent(input$map_marker_click, ...)` to set
    #   `app_state$school_a_id <- click$id`, highlight the selected school ring, and look up
    #   its board anchor with `get_board_median(atlas_data$board_medians, rec$board_number, rec$school_level, app_state$year)`.

    # Sample query used by the stub selector & preview
    mapped_year_schools <- reactive({
      atlas_data$schools |>
        filter(.data$year == app_state$year, .data$has_coords) |>
        arrange(.data$school_name)
    })

    observeEvent(app_state$year, {
      yr_schools <- mapped_year_schools()
      choices <- setNames(
        yr_schools$school_number,
        paste0(yr_schools$school_name, " (", yr_schools$board_name, ")")
      )

      updateSelectizeInput(
        session,
        "demo_school_pick",
        choices = choices,
        selected = app_state$school_a_id,
        server = TRUE
      )
      updateSelectInput(session, "demo_year_pick", selected = app_state$year)
    }, ignoreNULL = TRUE)

    observeEvent(input$demo_year_pick, {
      if (!is.null(input$demo_year_pick) && nzchar(input$demo_year_pick)) {
        app_state$year <- input$demo_year_pick
      }
    }, ignoreInit = TRUE)

    observeEvent(input$demo_school_pick, {
      if (!is.null(input$demo_school_pick) && nzchar(input$demo_school_pick)) {
        app_state$school_a_id <- input$demo_school_pick
      }
    }, ignoreInit = TRUE)

    observeEvent(input$go_compare, {
      open_compare_for_school(app_state, atlas_data, app_state$school_a_id)
    })

    output$stub_status <- renderUI({
      rec <- get_school_record(atlas_data$schools, app_state$school_a_id, app_state$year)
      n_mapped <- nrow(mapped_year_schools())

      school_label <- if (nrow(rec) == 1L) {
        paste0(
          rec$school_name, " (", rec$board_name, " \u00b7 ",
          rec$school_level, " \u00b7 Low-income: ", fmt_pct(rec$pct_low_income), ")"
        )
      } else {
        "No record in selected year"
      }

      div(
        class = "atlas-panel mt-3",
        tags$small(
          class = "text-muted d-block",
          paste0("Mapped schools in ", fmt_year_short(app_state$year), ": ", comma(n_mapped))
        ),
        div(class = "fw-semibold mt-1", paste("Active School A:", school_label))
      )
    })

    # TODO: remove preview outputs when replacing stub
    output$preview_schools <- renderTable({
      mapped_year_schools() |>
        select(
          "school_number", "school_name", "board_name",
          "school_level", "latitude", "longitude",
          "pct_low_income", "pct_no_credential"
        ) |>
        head(5L)
    })

    output$preview_board_medians <- renderTable({
      atlas_data$board_medians |>
        filter(.data$year == app_state$year) |>
        select(
          "board_number", "board_name", "school_level",
          "n_schools", "median_low_income", "median_no_credential"
        ) |>
        head(5L)
    })
  })
}
