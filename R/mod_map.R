# ==============================================================================
# Figure 1: Ontario School Map (Province & Neighbourhood Views)
# Owner: Tanmay
# Stylesheet: www/map.css  |  Cluster JS: www/leaflet_clusters.js
# Standalone test runner: dev/run_mod_map.R
# ==============================================================================
#
# WHAT FIGURE 1 DOES
# A full-window map of Ontario's schools for one school year. Zoomed out,
# schools are grouped into numbered clusters coloured by the median of the
# chosen background measure; zoomed in, each school is one dot. The user can
# filter, search, change the year, select a school to see its detail card,
# and hand that school to the comparison view (Figure 2A).
#
# HOW THIS MODULE IS USED
# - app.R shows `mod_map_ui("map")` as the "map" view and calls
#   `mod_map_server("map", app_state, atlas_data)`.
# - app.R already loads www/map.css and www/leaflet_clusters.js for us.
# - This module talks to other views ONLY through `app_state` (R/02_state.R).
#
# ARGUMENTS
# - id:         module id ("map"); every input/output id below gets "map-" in front.
# - app_state:  the shared reactiveValues from init_app_state().
# - atlas_data: the data list from load_atlas_data() (read only).
#
# APP_STATE: WHAT THIS MODULE READS AND WRITES
# - year           read + write. The timeline sets it; if another view
#                  changes it, the timeline moves to match.
# - map_filters    read + write: board, school_type, school_level, colour_by.
#                  The dropdowns and colour toggle start from it and write
#                  every change back, so they are kept when the user returns.
# - school_a_id    written (via open_compare_for_school()) when the user
#                  clicks "Compare with another school". 6-character id.
# - school_b_id    written by open_compare_for_school() (best match), if the
#                  matcher is loaded.
# - active_view    changed only through open_compare_for_school() ->
#                  navigate_to("compare").
#   Each two-way link only writes when the value actually differs, so the
#   map and app_state can't update each other in a loop.
#
# INPUTS (all inside the module; Shiny adds the "map-" prefix)
# - search:          school id picked in the "Search school..." box
# - board, school_type, school_level, colour_by:  the explore-card controls
# - year:            timeline label, e.g. "2024-25"
# - map_zoom, map_center, map_bounds, map_marker_click:  sent by Leaflet
# - clear_selection, compare, zoom_to_explore, back_to_ontario:  buttons
#
# OUTPUTS
# - map:          the Leaflet map (drawn once; later changes via leafletProxy)
# - info_card:    province card (school count) or the selected school's card
# - key_measure, key_note:  the map key's measure name and zoom-aware lines
# - breadcrumb:   city near the map centre (zoomed in only)
# - zoom_button:  "+ Zoom to Explore Schools" or "Back to Ontario"
# - footnote:     "1 Board median..." line with the year
#
# MISSING DATA (shown as missing, never as 0)
# - Shares that weren't reported: grey dots, "No reported value" in the key,
#   "-" in the detail table. Clusters with no reported values are grey.
# - Enrolment suppressed ("SP") or unavailable: "Enrolment not reported".
# - Schools without coordinates can't be drawn. They are left out of the map
#   and the count (which says "with coordinates"); the info card adds a line
#   saying how many matching schools aren't shown. Other figures still get
#   them, because only this module drops them.
# - Schools without a city: the search list shows just their board, and the
#   breadcrumb uses the nearest school that has a city.
#
# ACCESSIBILITY
# - Every control has a label (the search and timeline labels are hidden on
#   screen but read by screen readers; see www/map.css).
# - Everything works with the keyboard: Tab through the controls, arrow keys
#   on the timeline, and the search box selects a school without the mouse.
#   Clicking dots needs a mouse, so search is the keyboard route.
# - The info card is an aria-live region, so screen readers announce the
#   selected school. The X button has an aria-label.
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
#   source("R/mod_map.R")
#   map_points(atlas_data, "2024-2025")   # the schools drawn for one year
# ==============================================================================


# ------------------------------------------------------------------------------
# Data helpers (pure functions: no Shiny, easy to test in the console)
# ------------------------------------------------------------------------------
# These reuse Daniel's shared pieces instead of re-inventing them:
#   R/00_config.R       -> bin_background_share(), ATLAS_BIN_LABELS,
#                          ATLAS_MISSING_LABEL, ATLAS_PALETTE (colours)
#   R/03_utils_format.R -> fmt_pct(), fmt_enrolment()
#   data/board_medians.rds (atlas_data$board_medians) -> board medians

# The five colour classes, in legend order, with the fill colour of each.
# Built from Daniel's palette so the whole app shares one set of colours.
MAP_CLASS_FILLS <- setNames(
  c(ATLAS_PALETTE$bins, ATLAS_PALETTE$missing),
  c(ATLAS_BIN_LABELS, ATLAS_MISSING_LABEL)
)

# The two background measures Figure 1 can colour by:
# column name in atlas_data$schools = label shown to users.
MAP_MEASURES <- c(
  pct_low_income    = "Low-income share",
  pct_no_credential = "Parents: no credential"
)

# Matching column prefix in map_points(): "low_income" gives low_income
# (the 0-1 value) and low_income_fill (its colour).
MAP_MEASURE_COLUMNS <- c(
  pct_low_income    = "low_income",
  pct_no_credential = "no_credential"
)

# Ontario's bounding box (lng/lat), used for the province view.
MAP_ONTARIO_BOUNDS <- list(lng1 = -95.16, lat1 = 41.68, lng2 = -74.34, lat2 = 56.86)
# Panning limit around Ontario + surrounding North American context so users
# cannot drift off to other parts of the world.
MAP_MAX_BOUNDS <- list(lng1 = -118, lat1 = 31, lng2 = -48, lat2 = 65)
MAP_ONTARIO_FILL_OPACITY <- 0.65
MAP_ONTARIO_OUTLINE_WEIGHT <- 1.5
MAP_ONTARIO_OUTLINE_COLOUR <- "#75817B"
MAP_REFERENCE_TILE_OPTIONS <- list(
  maxNativeZoom = 16L,
  updateWhenIdle = FALSE,
  keepBuffer = 4L
)

# Zoom level (about city-district scale) where clusters break into single dots.
MAP_DOTS_ZOOM <- 12

# Where "+ Zoom to Explore Schools" goes when no board is chosen: central
# Toronto, at the zoom where single dots appear.
MAP_TORONTO_VIEW <- list(lng = -79.40, lat = 43.70, zoom = MAP_DOTS_ZOOM)

# Zoom level the map flies to when a school is chosen in the search box
# (neighbourhood scale: past MAP_DOTS_ZOOM, so the school shows as its own dot).
MAP_SEARCH_ZOOM <- 15


#' Put each share (0-1) into one of the five colour classes
#'
#' @param x Numeric vector on the 0-1 scale (NA = not reported).
#' @return Character vector: "Below 5%", "5 to under 10%", "10 to under 20%",
#'   "20% or more" or "No reported value".
#' @examples map_colour_class(c(0.02, 0.05, 0.15, 0.4, NA))
map_colour_class <- function(x) {
  # Daniel's binning (left-closed: exactly 0.05 goes in "5 to under 10%")
  as.character(bin_background_share(x))
}


#' Look up the fill colour (hex) for each colour class
#'
#' @param class Character vector of class labels from map_colour_class().
#' @return Character vector of hex colours (unknown labels get the grey).
map_class_fill <- function(class) {
  fill <- unname(MAP_CLASS_FILLS[class])
  fill[is.na(fill)] <- MAP_CLASS_FILLS[[ATLAS_MISSING_LABEL]]
  fill
}


#' Shorten a school name for map labels ("Agincourt Junior Public School"
#' -> "Agincourt Junior PS")
#'
#' Only the common ending is abbreviated; the rest of the name is kept.
#'
#' @param school_name Character vector of full school names.
#' @return Character vector of short names.
map_short_name <- function(school_name) {
  # Ending to look for = abbreviation (checked in this order, at the end only)
  endings <- c(
    "Public School"        = "PS",
    "Elementary School"    = "ES",
    "Catholic School"      = "CS",
    "Secondary School"     = "SS",
    "High School"          = "HS",
    "Collegiate Institute" = "CI",
    "Middle School"        = "MS"
  )
  out <- school_name
  for (ending in names(endings)) {
    pattern <- paste0(" ", ending, "$")  # "$" = only at the end of the name
    out <- sub(pattern, paste0(" ", endings[[ending]]), out)
  }
  out
}


#' Board medians of the two background measures, by board x level x year
#'
#' Daniel's pipeline already computes these (median across the board's schools
#' at the same school level in the same year, NAs ignored), so we just keep
#' the columns the map needs. Call it once when the module starts.
#'
#' @param atlas_data The list from load_atlas_data().
#' @return Data frame: year, board_number, school_level,
#'   board_median_low_income, board_median_no_credential.
map_board_medians <- function(atlas_data) {
  atlas_data$board_medians |>
    select(
      "year", "board_number", "school_level",
      board_median_low_income    = "median_low_income",
      board_median_no_credential = "median_no_credential"
    )
}


#' All schools for one year that match the filters, with or without coordinates
#'
#' map_points() keeps only the ones with coordinates; the info card uses the
#' rest to say how many schools can't be shown, so the count stays honest.
#'
#' @param atlas_data The list from load_atlas_data().
#' @param year Character school year, e.g. "2024-2025".
#' @param filters List like app_state$map_filters: `board` (a board_number),
#'   `school_type`, `school_level`. "ALL" (or NULL) means "don't filter".
#'   Other entries (e.g. `colour_by`) are ignored here.
#' @return Rows of atlas_data$schools (all columns).
map_filter_schools <- function(atlas_data, year, filters = list()) {
  # TRUE when a filter is actually set (not NULL, not "ALL")
  is_set <- function(value) !is.null(value) && !identical(value, "ALL")

  schools <- filter(atlas_data$schools, .data$year == .env$year)

  if (is_set(filters$board)) {
    schools <- filter(schools, .data$board_number == .env$filters$board)
  }
  if (is_set(filters$school_type)) {
    schools <- filter(schools, .data$school_type == .env$filters$school_type)
  }
  if (is_set(filters$school_level)) {
    schools <- filter(schools, .data$school_level == .env$filters$school_level)
  }
  schools
}


#' Schools that can be drawn on the map for one year, after the filters
#'
#' Convenience wrapper: filters, then calls map_points_from_schools(). Handy
#' in the console; the module filters once itself and reuses the result.
#'
#' @inheritParams map_filter_schools
#' @return See map_points_from_schools().
map_points <- function(atlas_data, year, filters = list()) {
  map_points_from_schools(map_filter_schools(atlas_data, year, filters))
}


#' Turn already-filtered schools into map points
#'
#' @param schools Rows from map_filter_schools() (with or without coordinates).
#' @return One row per mappable school, with ids, labels, coordinates, both
#'   measures (0-1), display strings, and a colour class + fill per measure.
map_points_from_schools <- function(schools) {
  schools |>
    filter(.data$has_coords) |>   # no coordinates = can't be drawn
    transmute(
      id           = .data$school_number,   # 6-character id (= school_a_id)
      name         = .data$school_name,
      short_name   = map_short_name(.data$school_name),
      board_number = .data$board_number,
      board_name   = .data$board_name,
      school_type  = .data$school_type,
      school_level = .data$school_level,
      grade_range  = .data$grade_range,
      city         = .data$city,            # NA for a few schools
      latitude     = .data$latitude,
      longitude    = .data$longitude,

      # Enrolment text for the detail card. Suppressed ("SP") and unavailable
      # both read "Enrolment not reported". %in% (not ==) so a missing status
      # also counts as "not reported" instead of giving NA.
      enrolment_text = if_else(
        .data$enrolment_status %in% "reported" & !is.na(.data$enrolment),
        paste(fmt_enrolment(.data$enrolment, .data$enrolment_status),
              "students enrolled"),
        "Enrolment not reported"
      ),

      # The two measures, kept on the 0-1 scale (NA = not reported)
      low_income    = .data$pct_low_income,
      no_credential = .data$pct_no_credential,

      # Display strings (0.15 -> "15%"; NA -> "No reported value", never 0)
      low_income_text    = fmt_pct(.data$pct_low_income, na_label = ATLAS_MISSING_LABEL),
      no_credential_text = fmt_pct(.data$pct_no_credential, na_label = ATLAS_MISSING_LABEL),

      # Colour class and fill for each measure
      low_income_class    = map_colour_class(.data$pct_low_income),
      low_income_fill     = map_class_fill(.data$low_income_class),
      no_credential_class = map_colour_class(.data$pct_no_credential),
      no_credential_fill  = map_class_fill(.data$no_credential_class)
    )
}


#' Choices for the board / type / level dropdowns
#'
#' Built from every year so the lists don't change with the timeline. A few
#' boards were renamed over the years; each board is listed under its most
#' recent name.
#'
#' @param atlas_data The list from load_atlas_data().
#' @return List with `board`, `school_type`, `school_level`: named character
#'   vectors (names = shown text, values = what map_points() filters on),
#'   each starting with an "All ..." option whose value is "ALL".
map_filter_choices <- function(atlas_data) {
  boards <- atlas_data$schools |>
    arrange(desc(.data$year)) |>
    distinct(.data$board_number, .keep_all = TRUE) |>
    arrange(.data$board_name)

  types  <- sort(unique(atlas_data$schools$school_type))
  levels <- sort(unique(atlas_data$schools$school_level))

  list(
    board        = c("All boards" = "ALL", setNames(boards$board_number, boards$board_name)),
    school_type  = c("All types" = "ALL", setNames(types, types)),
    school_level = c("All levels" = "ALL", setNames(levels, levels))
  )
}


#' Info card text for the number of schools on the map
#'
#' @param n Number of mappable schools after filters.
map_count_text <- function(n) {
  paste(comma(n), if (n == 1) "school" else "schools", "with coordinates")
}


#' Info card note about schools that match the filters but have no
#' coordinates (so they can't be drawn)
#'
#' @param n_missing Number of such schools.
#' @return One sentence, or NULL when every matching school is on the map.
map_no_coords_text <- function(n_missing) {
  if (n_missing == 0) return(NULL)
  if (n_missing == 1) {
    "1 more school has no coordinates and isn't shown."
  } else {
    paste(comma(n_missing), "more schools have no coordinates and aren't shown.")
  }
}


#' Choices for the "Search school..." box
#'
#' Many school names repeat (in 2024-25, 496 names are shared), so the shown
#' text adds the board and city. A few schools are split into an elementary
#' and a secondary part with the same name, board and city; only for those
#' the level is added too, so every option reads differently.
#'
#' @param pts Data frame from map_points() (the schools currently on the map).
#' @return Named character vector: names = "School name (Board | City)" or
#'   "School name (Board | City | Level)", values = 6-character school ids.
#'   Sorted by school name.
map_search_choices <- function(pts) {
  # No schools match the filters: an empty list. (Without this, paste0()
  # below would still return one string, " ()", and setNames() would fail.)
  if (nrow(pts) == 0) return(character(0))

  pts <- pts[order(pts$name, pts$board_name, pts$city), ]
  # A few schools have no city; show just the board for those (not "NA").
  details <- ifelse(
    is.na(pts$city),
    pts$board_name,
    paste(pts$board_name, pts$city, sep = " | ")
  )

  # Labels that would appear more than once get the school level added.
  label <- paste(pts$name, details)
  repeated <- label %in% label[duplicated(label)]
  details[repeated] <- paste(details[repeated], pts$school_level[repeated], sep = " | ")

  setNames(pts$id, paste0(pts$name, " (", details, ")"))
}


#' Is the map zoomed in far enough to show single dots instead of clusters?
#'
#' The map can sit between whole zoom levels (zoomSnap = 0.25). The cluster
#' plugin rounds the zoom to the nearest whole level before deciding, so we
#' round the same way (floor(z + 0.5) matches JavaScript's Math.round).
#'
#' @param zoom The map's zoom level (input$map_zoom; NULL before it is drawn).
#' @return TRUE when single dots are shown, FALSE when clusters are.
map_is_zoomed_in <- function(zoom) {
  !is.null(zoom) && floor(zoom + 0.5) >= MAP_DOTS_ZOOM
}


#' The two explanation lines at the bottom of the map key
#'
#' @param zoomed_in TRUE when single dots are shown (see map_is_zoomed_in()).
#' @return Character vector of two lines.
map_key_note <- function(zoomed_in) {
  if (zoomed_in) {
    c("One dot = one school", "Colour = school's reported value")
  } else {
    c("Number = schools in cluster", "Colour = median of schools in this cluster")
  }
}


#' City of the school nearest to a point (for the place breadcrumb)
#'
#' The data has no neighbourhood names, so the breadcrumb shows the city.
#' Schools without a city are skipped, so the nearest one that has a city wins.
#'
#' @param pts Data frame from map_points().
#' @param lng,lat The point, e.g. the map centre.
#' @return One city name, or NA if there are no schools or no point.
map_nearest_city <- function(pts, lng, lat) {
  pts <- pts[!is.na(pts$city), ]
  if (nrow(pts) == 0 || is.null(lng) || is.null(lat)) return(NA_character_)
  # Away from the equator a degree of longitude is shorter than a degree of
  # latitude; multiplying by cos(latitude) makes the two comparable.
  dx <- (pts$longitude - lng) * cos(lat * pi / 180)
  dy <- pts$latitude - lat
  pts$city[which.min(dx^2 + dy^2)]
}


#' The small School vs Board table in the detail card
#'
#' Board = median across schools in the same board, same school level and
#' same year (NAs ignored), from Daniel's precomputed board medians.
#'
#' @param school One row of map_points() (the selected school).
#' @param board_medians Output of map_board_medians().
#' @param year Character school year, e.g. "2024-2025".
#' @return Data frame with columns background, school, board (display text;
#'   missing values shown as "No data").
map_detail_table <- function(school, board_medians, year) {
  # Daniel's lookup helper; 0 rows if the board has no median that year.
  board <- get_board_median(board_medians, school$board_number, school$school_level, year)
  board_values <- if (nrow(board) == 1) {
    c(board$board_median_low_income, board$board_median_no_credential)
  } else {
    c(NA_real_, NA_real_)
  }

  data.frame(
    background = unname(MAP_MEASURES),   # "Low-income share", "Parents: no credential"
    school = fmt_pct(c(school$low_income, school$no_credential), na_label = "No data"),
    board  = fmt_pct(board_values, na_label = "No data")
  )
}


#' Turn a timeline label back into a data year ("2024-25" -> "2024-2025")
#'
#' @param label Character display label from ATLAS_YEAR_LABELS.
#' @return Character year as stored in the data (NA if not recognised).
map_year_from_label <- function(label) {
  names(ATLAS_YEAR_LABELS)[match(label, ATLAS_YEAR_LABELS)]
}


#' JavaScript for the cluster icons (see www/leaflet_clusters.js)
#'
#' Passes our colour classes to atlasClusterIcon() so the JS uses the same
#' breaks and colours as the dots and the key.
map_cluster_icon_js <- function() {
  inner_breaks <- ATLAS_BIN_BREAKS[is.finite(ATLAS_BIN_BREAKS)]
  classes <- sprintf(
    "{breaks: [%s], fills: [%s], missing: '%s'}",
    paste(inner_breaks, collapse = ", "),
    paste0("'", ATLAS_PALETTE$bins, "'", collapse = ", "),
    ATLAS_PALETTE$missing
  )
  JS(sprintf("function (cluster) { return atlasClusterIcon(cluster, %s); }", classes))
}


# ------------------------------------------------------------------------------
# UI
# ------------------------------------------------------------------------------

#' "Explore schools" card (left panel)
#'
#' The dropdowns start with only their "All ..." option; the server fills in
#' the rest from the data (the UI function has no access to atlas_data).
#'
#' @param ns The module's namespace function.
map_explore_ui <- function(ns) {
  div(
    class = "atlas-map-explore",
    div(class = "atlas-kicker", "FIGURE 1 / FIND A SCHOOL"),
    h2(class = "atlas-map-explore-title", "Explore schools"),
    p(
      class = "atlas-next-step",
      tags$strong("First: "), "Search for a school, or zoom in and click a dot to inspect it.",
      tags$br(),
      tags$strong("Next: "), "Click \"Next: Compare with another school\" in its card."
    ),
    # Server-side search: the browser only receives the names that match what
    # the user types, not all ~4,900 schools at once. The server fills it in.
    # The wrapper classes below only exist so www/map.css can style the
    # search box, the dropdowns and the colour toggle differently.
    div(
      class = "atlas-map-search",
      # The label is hidden on screen (the placeholder says it) but kept for
      # screen readers.
      selectizeInput(
        ns("search"), "Search school",
        choices = NULL,
        options = list(placeholder = "Search school...")  # ... = "..."
      )
    ),
    div(
      class = "atlas-map-filters",
      selectizeInput(
        ns("board"), "School board",
        choices = c("All boards" = "ALL"),
        options = list(onInitialize = I("function() { this.$control_input.prop('readonly', true); }"))
      ),
      selectizeInput(
        ns("school_type"), "School type",
        choices = c("All types" = "ALL"),
        options = list(onInitialize = I("function() { this.$control_input.prop('readonly', true); }"))
      ),
      selectizeInput(
        ns("school_level"), "School level",
        choices = c("All levels" = "ALL"),
        options = list(onInitialize = I("function() { this.$control_input.prop('readonly', true); }"))
      )
    ),
    div(
      class = "atlas-map-colour-by",
      radioGroupButtons(
        inputId = ns("colour_by"),
        label = "Colour schools by",
        # Button text = names, values = the colour_by codes in app_state
        choices = setNames(names(MAP_MEASURES), MAP_MEASURES),
        selected = "pct_low_income",
        direction = "vertical",
        justified = TRUE
      )
    )
  )
}

#' Map key card: one swatch per colour class
#'
#' @param measure_label Name of the measure the dots are coloured by (text or
#'   an output that shows it).
#' @param note Explanation lines under the swatches (an output, because the
#'   text changes with the zoom).
map_key_ui <- function(measure_label, note) {
  items <- lapply(names(MAP_CLASS_FILLS), function(class) {
    tags$li(
      span(
        class = "atlas-map-key-swatch",
        style = paste0("background-color: ", MAP_CLASS_FILLS[[class]], ";"),
        `aria-hidden` = "true"   # decoration only; the text says the class
      ),
      class
    )
  })

  div(
    class = "atlas-map-key",
    h2(class = "atlas-map-key-title", "Map key"),
    div(class = "atlas-map-key-measure", measure_label),
    tags$ul(class = "atlas-map-key-list", items),
    note
  )
}

#' Info card (top right) when no school is selected
#'
#' @param n Number of schools on the map (selected year, after filters).
#' @param n_missing Number of matching schools without coordinates.
map_province_card <- function(n, n_missing = 0) {
  div(
    class = "atlas-map-info",
    div(class = "atlas-map-info-label", "Province view"),
    div(class = "atlas-map-info-count", map_count_text(n)),
    # Empty (takes no space) when every matching school has coordinates
    div(class = "atlas-map-info-note", map_no_coords_text(n_missing)),
    div(
      class = "atlas-map-info-hint",
      if (n == 0) "No schools match these filters." else "Zoom in to see individual schools."
    )
  )
}

#' Detail card (top right) for the selected school
#'
#' @param ns The module's namespace function (for the close button's id).
#' @param school One row of map_points().
#' @param table Output of map_detail_table().
#' @param year Character school year, e.g. "2024-2025".
map_detail_card <- function(ns, school, table, year) {
  # One <tr> per background measure
  rows <- lapply(seq_len(nrow(table)), function(i) {
    tags$tr(
      tags$th(scope = "row", table$background[i]),
      tags$td(table$school[i]),
      tags$td(table$board[i])
    )
  })

  div(
    class = "atlas-map-info atlas-map-detail",
    div(
      class = "atlas-map-detail-header",
      div(class = "atlas-map-info-label", "Selected school"),
      actionButton(
        ns("clear_selection"), "X",   # X clears the selection; aria-label gives the full meaning
        class = "atlas-map-detail-close",
        `aria-label` = "Clear selected school"   # read out by screen readers
      )
    ),
    h2(class = "atlas-map-detail-name", school$name),
    div(
      class = "atlas-map-detail-meta",
      paste(school$board_name, school$school_type, school$school_level, sep = " | ")
    ),
    div(
      class = "atlas-map-detail-enrolment",
      div(class = "atlas-map-detail-enrolment-count", school$enrolment_text),
      div(class = "atlas-map-detail-enrolment-year", fmt_year_short(year))
    ),
    tags$table(
      class = "atlas-map-detail-table",
      tags$thead(tags$tr(
        tags$th(scope = "col", "Background"),
        tags$th(scope = "col", "School"),
        tags$th(scope = "col", HTML("Board<sup>1</sup>"))
      )),
      tags$tbody(rows)
    ),
    div(
      class = "atlas-map-info-note",
      style = "margin-top: 6px; margin-bottom: 10px;",
      HTML("<sup>1</sup> Board median across same-level schools in this year.")
    ),
    # Hands the school to Figure 2A (see input$compare in the server)
    actionButton(
      ns("compare"), "Next: Compare with another school",
      class = "atlas-map-compare-btn"
    )
  )
}

#' School-year timeline card (bottom centre)
#'
#' The slider shows display labels ("2024-25"); the server converts them back
#' to data years with map_year_from_label().
map_timeline_ui <- function(id) {
  div(
    class = "atlas-map-timeline",
    div(
      class = "atlas-map-timeline-text",
      div(class = "atlas-map-timeline-title", "School year"),
      div(class = "atlas-map-timeline-hint", "Drag to explore")
    ),
    sliderTextInput(
      inputId = id,
      # Hidden on screen (the card title says it) but read by screen readers.
      # Keyboard: Tab to the slider, then the arrow keys change the year.
      label = "School year",
      choices = unname(ATLAS_YEAR_LABELS),
      selected = ATLAS_YEAR_LABELS[[ATLAS_DEFAULT_YEAR]],
      grid = TRUE,
      hide_min_max = TRUE,
      force_edges = TRUE,
      width = "100%"
    )
  )
}

mod_map_ui <- function(id) {
  ns <- NS(id)  # adds the module id ("map") to every input/output id

  # All map.css rules are scoped under .atlas-map-shell.
  div(
    class = "atlas-view atlas-map-shell",
    leafletOutput(ns("map"), width = "100%", height = "100%"),
    div(
      class = "atlas-map-sidebar",
      map_explore_ui(ns),
      map_key_ui(
        measure_label = textOutput(ns("key_measure"), inline = TRUE),
        note = uiOutput(ns("key_note"))
      )
    ),
    # Top-right card: province view, or the detail card when a school is
    # selected. The server picks which one. aria-live = "polite" makes screen
    # readers announce the new content when it changes.
    uiOutput(ns("info_card"), `aria-live` = "polite"),
    map_timeline_ui(ns("year")),
    # Footnote for "Board1" in the detail card (bottom left of the map)
    div(class = "atlas-map-footnote", textOutput(ns("footnote"), inline = TRUE)),
    # These two change with the zoom, so the server builds them:
    uiOutput(ns("breadcrumb")),   # place name, top centre (zoomed in only)
    uiOutput(ns("zoom_button"))   # "+ Zoom to Explore Schools" / "Back to Ontario"
  )
}


# ------------------------------------------------------------------------------
# Server
# ------------------------------------------------------------------------------
mod_map_server <- function(id, app_state, atlas_data) {
  moduleServer(id, function(input, output, session) {

    # The base map is drawn once. Later steps change it through leafletProxy()
    # so the user's zoom and position are kept.
    output$map <- renderLeaflet({
      # zoomSnap = 0.25 lets fitBounds() fill the window with Ontario instead
      # of rounding down to a whole zoom level.
      map <- leaflet(options = leafletOptions(
        minZoom = 4.5,
        zoomSnap = 0.25,
        maxBoundsViscosity = 1.0,
        # Canvas avoids creating one SVG/DOM node per school in the province
        # view. Cluster bubbles remain ordinary HTML div icons.
        preferCanvas = TRUE
      )) |>
        # Panes stack the layers: base tiles, then the Ontario shape, then the
        # place-name labels on top so the shape doesn't hide them.
        addMapPane("ontario_outline", zIndex = 300) |>
        addMapPane("place_labels", zIndex = 350) |>
        # The selected school's ring sits above the school dots (Leaflet
        # draws those at 400) but below cluster bubbles (600), so when zoomed
        # out it doesn't float over a cluster.
        addMapPane("selected_school", zIndex = 450) |>
        # Esri's light grey canvas works without an API key (CARTO's tiles
        # now need one). Its labels come as a separate layer.
        addProviderTiles(
          providers$Esri.WorldGrayCanvas,
          options = do.call(tileOptions, MAP_REFERENCE_TILE_OPTIONS)
        ) |>
        addTiles(
          urlTemplate = paste0(
            "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/",
            "World_Light_Gray_Reference/MapServer/tile/{z}/{y}/{x}"
          ),
          attribution = "",
          options = tileOptions(
            pane = "place_labels",
            maxNativeZoom = MAP_REFERENCE_TILE_OPTIONS$maxNativeZoom,
            updateWhenIdle = MAP_REFERENCE_TILE_OPTIONS$updateWhenIdle,
            keepBuffer = MAP_REFERENCE_TILE_OPTIONS$keepBuffer
          )
        )

      # Ontario as a pale cream shape with a thin grey border. Daniel's
      # pipeline stores the simplified Natural Earth boundary as a plain data
      # frame of `lng`/`lat` points (an NA row separates the mainland from an
      # island ring), so addPolygons() can draw it without the sf package.
      # load_atlas_data() stops the app if the file is missing, so it is
      # always here. It sits in its own pane under the labels and the school
      # dots, and ignores clicks so they still reach the map.
      outline <- atlas_data$ontario_outline

      map |>
        addPolygons(
          lng = outline$lng, lat = outline$lat,
          fillColor = ATLAS_PALETTE$map_ontario,
          fillOpacity = MAP_ONTARIO_FILL_OPACITY,
          color = MAP_ONTARIO_OUTLINE_COLOUR,
          weight = MAP_ONTARIO_OUTLINE_WEIGHT,
          options = pathOptions(pane = "ontario_outline", interactive = FALSE)
        ) |>
        setMaxBounds(
          MAP_MAX_BOUNDS$lng1, MAP_MAX_BOUNDS$lat1,
          MAP_MAX_BOUNDS$lng2, MAP_MAX_BOUNDS$lat2
        ) |>
        fitBounds(
          MAP_ONTARIO_BOUNDS$lng1, MAP_ONTARIO_BOUNDS$lat1,
          MAP_ONTARIO_BOUNDS$lng2, MAP_ONTARIO_BOUNDS$lat2
        ) |>
        # The left side is taken by our cards, so move the +/- buttons. Also
        # give the map a name for screen readers and bind zoom-based dot sizing.
        htmlwidgets::onRender(paste(
          "function (el, x) {",
          "  this.zoomControl.setPosition('bottomright');",
          "  el.setAttribute('role', 'region');",
          "  el.setAttribute('aria-label', 'Map of Ontario schools. Use the search box to select a school with the keyboard.');",
          "  if (window.atlasBindZoomDotScaling) window.atlasBindZoomDotScaling(this);",
          "}"
        ))
    })

    # The timeline and app_state$year follow each other. Each side only
    # updates the other when the value actually differs, so they can't loop.
    # Dragging the timeline can emit several intermediate values. Wait for a
    # brief pause before changing shared state so Leaflet does not rebuild all
    # school markers for every step of a fast drag.
    year_input <- debounce(reactive(input$year), millis = 150)
    observeEvent(year_input(), {
      year <- map_year_from_label(year_input())
      # Ignore a label we don't recognise rather than setting the year to NA.
      if (is.na(year)) return()
      if (!identical(year, app_state$year)) {
        app_state$year <- year
      }
    }, ignoreInit = TRUE)

    # Another view can change the year too; move the slider to match.
    observeEvent(app_state$year, {
      label <- fmt_year_short(app_state$year)
      if (!identical(label, input$year)) {
        updateSliderTextInput(session, "year", selected = label)
      }
    })

    # Colour-by toggle <-> app_state$map_filters$colour_by, same pattern as the
    # year. Writing back keeps the choice when the user returns to the map.
    observeEvent(input$colour_by, {
      filters <- app_state$map_filters
      if (!identical(input$colour_by, filters$colour_by)) {
        filters$colour_by <- input$colour_by
        app_state$map_filters <- filters
      }
    }, ignoreInit = TRUE)

    observeEvent(app_state$map_filters$colour_by, {
      colour_by <- app_state$map_filters$colour_by
      if (!identical(colour_by, input$colour_by)) {
        updateRadioGroupButtons(session, "colour_by", selected = colour_by)
      }
    })

    # Key title. colour_by() is defined further down (with the filters); that's
    # fine because this code only runs once the whole server function is set up.
    output$key_measure <- renderText({
      MAP_MEASURES[[colour_by()]]
    })

    # Board / type / level dropdowns. Fill in the full choice lists once, with
    # whatever app_state already holds selected.
    filter_choices <- map_filter_choices(atlas_data)
    for (name in names(filter_choices)) {
      updateSelectInput(
        session, name,
        choices = filter_choices[[name]],
        selected = isolate(app_state$map_filters[[name]])
      )
    }

    # Keep one dropdown and its entry in app_state$map_filters in step, both
    # ways, only writing when the value differs (same pattern as the year).
    sync_filter <- function(name) {
      observeEvent(input[[name]], {
        filters <- app_state$map_filters
        value <- input[[name]]
        # If the dropdown is emptied (e.g. text deleted with Backspace), don't
        # save the empty value: "" would match no schools and character(0)
        # would break the filtering. Put the dropdown back to the saved value.
        if (is.null(value) || length(value) == 0 || !nzchar(value)) {
          updateSelectInput(session, name, selected = filters[[name]])
          return()
        }
        if (!identical(value, filters[[name]])) {
          filters[[name]] <- value
          app_state$map_filters <- filters
        }
      }, ignoreInit = TRUE)

      observeEvent(app_state$map_filters[[name]], {
        value <- app_state$map_filters[[name]]
        if (!identical(value, input[[name]])) {
          updateSelectInput(session, name, selected = value)
        }
      })
    }
    sync_filter("board")
    sync_filter("school_type")
    sync_filter("school_level")

    # --- Split map_filters into "which schools" and "which colour" ----------
    #
    # app_state$map_filters is ONE reactive value holding a list (board,
    # school_type, school_level, colour_by). Shiny tracks it as a whole: any
    # code that reads it re-runs when ANY entry changes. So if the filtering
    # read map_filters directly, clicking the colour toggle would re-filter
    # all 39k rows, refill the 4,941 search choices and rebuild the info card,
    # ring and breadcrumb, even though the same schools are on the map.
    #
    # A plain reactive() that picks out some entries wouldn't help: it would
    # re-run on every change and tell everything downstream to re-run too.
    # A reactiveVal() is different: setting it to a value counts as a change
    # even if the value is the same, so these observers only set it when the
    # value REALLY changed. Code that reads place_filters() therefore re-runs
    # only when board/type/level change, and code that reads colour_by() only
    # when the toggle changes.
    #
    # Both start with the current values, so nothing runs twice at startup.
    # isolate() reads a reactive value without depending on it (here, and
    # inside the observers so they don't re-trigger themselves).
    place_filter_names <- c("board", "school_type", "school_level")
    place_filters <- reactiveVal(isolate(app_state$map_filters[place_filter_names]))
    observe({
      f <- app_state$map_filters[place_filter_names]
      if (!identical(f, isolate(place_filters()))) place_filters(f)
    })

    colour_by <- reactiveVal(isolate(app_state$map_filters$colour_by))
    observe({
      cb <- app_state$map_filters$colour_by
      if (!identical(cb, isolate(colour_by()))) colour_by(cb)
    })

    # Filter ONCE per change: every school for the selected year that matches
    # the place filters, with or without coordinates. Depends on the year and
    # place filters only, NOT on the colour toggle. Both the map points and
    # the info card's "no coordinates" count are taken from this.
    filtered_all <- reactive({
      map_filter_schools(atlas_data, app_state$year, place_filters())
    })

    # The mappable schools (those with coordinates), ready to draw.
    year_points <- reactive({
      map_points_from_schools(filtered_all())
    })

    # How many matching schools have no coordinates (can't be drawn).
    no_coords_count <- reactive({
      sum(!filtered_all()$has_coords)
    })

    # Board medians are computed once when the module starts, not on redraws.
    board_medians <- map_board_medians(atlas_data)

    # The selected school's 6-character id (NULL = none selected). Set by the
    # search box and by clicking a dot; cleared by the Clear button or filters.
    selected_id <- reactiveVal(NULL)

    # The selected school's row from map_points() (0 rows if none).
    selected_school <- reactive({
      pts <- year_points()
      pts[pts$id %in% selected_id(), ]
    })

    # Search choices = the schools currently on the map (selected year, after
    # filters). Refilled whenever the year or filters change. If the selected
    # school is no longer on the map (filtered out, or not open that year),
    # the selection is cleared.
    search_choices <- reactive({
      map_search_choices(year_points())
    })

    last_search_sync_key <- NULL
    observe({
      if (!is.null(app_state$active_view) && !identical(app_state$active_view, "map")) return()
      pts <- year_points()
      sync_key <- list(year = app_state$year, filters = place_filters())
      if (identical(sync_key, last_search_sync_key)) return()
      last_search_sync_key <<- sync_key
      choices <- search_choices()
      current <- isolate(selected_id())
      if (!is.null(current) && !(current %in% pts$id)) {
        selected_id(NULL)
        current <- NULL
      }
      updateSelectizeInput(
        session, "search",
        choices = choices,
        selected = if (is.null(current)) character(0) else current,
        server = TRUE
      )
    })

    # A school chosen in the search box: select it and fly to it.
    # `last_search` remembers the box's previous value (a plain variable, not
    # reactive) so we can tell a real new choice from an echo.
    last_search <- ""
    observeEvent(input$search, {
      id <- input$search
      is_new_choice <- !identical(id, last_search)
      last_search <<- id  # "<<-" updates the variable outside this function
      # Skip the empty box, and the echo when the code above re-fills the box
      # with the school that is already selected (otherwise every year change
      # would fly the map back to that school). A cleared box can send NULL,
      # character(0) or "", so check for all three, in this order: nzchar()
      # of NULL or character(0) is empty, and `if` would stop with an error.
      if (is.null(id) || length(id) == 0 || !nzchar(id) || !is_new_choice) return()

      pts <- year_points()
      school <- pts[pts$id == id, ]
      if (nrow(school) == 0) return()

      selected_id(id)
      leafletProxy("map") |>
        flyTo(lng = school$longitude, lat = school$latitude, zoom = MAP_SEARCH_ZOOM)
    # ignoreNULL = FALSE: also run when the box is cleared to NULL, so
    # last_search is reset and picking the same school again still works.
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # --- Selection: click a dot, ring + label, detail card, Clear to clear -------

    # Clicking a dot selects it. Dots carry layerId = school id, so the click
    # tells us which school. The map doesn't move.
    observeEvent(input$map_marker_click, {
      id <- input$map_marker_click$id
      if (is.null(id)) return()
      selected_id(id)
      # Show the school in the search box too. Setting last_search first makes
      # the search observer treat the box's echo as old news, so it won't fly.
      last_search <<- id
      # The search box is server-side (server = TRUE): the browser only holds
      # the options matching what was last typed, so `selected = id` alone
      # leaves the box blank for a school that was never searched. Sending the
      # choices again (with server = TRUE) gives the browser this school's
      # label, so its name appears in the box.
      updateSelectizeInput(
        session, "search",
        choices = search_choices(),
        selected = id,
        server = TRUE
      )
    })

    # Clear button: clear the selection and empty the search box.
    observeEvent(input$clear_selection, {
      selected_id(NULL)
      last_search <<- ""
      updateSelectizeInput(session, "search", selected = character(0))
    })

    # Ring + short-name label in their own layer group, redrawn when the
    # selection or the year/filters change (the dots layer is left alone).
    observe({
      school <- selected_school()
      proxy <- leafletProxy("map") |> clearGroup("selected")
      if (nrow(school) == 0) return()

      proxy |>
        addCircleMarkers(
          lng = school$longitude, lat = school$latitude,
          group = "selected",
          radius = 9,
          fill = FALSE,                        # ring only, no fill
          color = ATLAS_PALETTE$accent, weight = 3, opacity = 1,
          # interactive = FALSE lets clicks pass through to the dot below.
          options = pathOptions(pane = "selected_school", interactive = FALSE),
          label = school$short_name,
          labelOptions = labelOptions(
            permanent = TRUE, direction = "right", offset = c(10, 0),
            className = "atlas-map-selected-label"
          )
        )
    })

    # "Compare with another school": hand the selected school to Figure 2A.
    # Daniel's open_compare_for_school() (R/02_state.R) sets
    # app_state$school_a_id to the 6-character id, picks the best-matched
    # school as B when the matcher is loaded, and calls navigate_to("compare").
    #
    # Coming back to the map needs no extra code: app.R only hides this view,
    # so the dropdowns and colour toggle keep their values, and the two-way
    # syncs above keep them equal to app_state$map_filters.
    observeEvent(input$compare, {
      school <- selected_school()
      if (nrow(school) != 1) return()
      open_compare_for_school(app_state, atlas_data, school$id)
    })

    # Top-right card: detail card when a school is selected, else province view.
    output$info_card <- renderUI({
      school <- selected_school()
      if (nrow(school) == 0) {
        # Mappable count + matching schools without coordinates (honest count),
        # both from the one filter pass above.
        return(map_province_card(nrow(year_points()), no_coords_count()))
      }
      table <- map_detail_table(school, board_medians, app_state$year)
      map_detail_card(session$ns, school, table, app_state$year)
    })

    output$footnote <- renderText({
      paste0(
        "Board median: same level and year. | Ontario school records, ",
        fmt_year_short_ascii(app_state$year), "."
      )
    })

    # --- Zoom-aware parts: key text, zoom buttons, place breadcrumb ----------

    # TRUE when single dots are shown, FALSE when clusters are. Leaflet sends
    # input$map_zoom after every zoom; we only change this value when it flips,
    # so the key and buttons aren't rebuilt on every small zoom step.
    zoomed_in <- reactiveVal(FALSE)
    observeEvent(input$map_zoom, {
      now_zoomed_in <- map_is_zoomed_in(input$map_zoom)
      if (!identical(now_zoomed_in, zoomed_in())) zoomed_in(now_zoomed_in)
    })

    output$key_note <- renderUI({
      lines <- map_key_note(zoomed_in())
      div(class = "atlas-map-key-note", lines[1], tags$br(), lines[2])
    })

    # Only one button shows at a time.
    output$zoom_button <- renderUI({
      if (zoomed_in()) {
        actionButton(session$ns("back_to_ontario"), "Back to Ontario",  # - = "-"
                     class = "atlas-map-zoom-btn")
      } else {
        actionButton(session$ns("zoom_to_explore"), "+ Zoom to Explore Schools",
                     class = "atlas-map-zoom-btn")
      }
    })

    # "+ Zoom to Explore Schools": go to the chosen board's schools if a board
    # filter is set, otherwise to Toronto.
    observeEvent(input$zoom_to_explore, {
      pts <- year_points()
      board_chosen <- !identical(place_filters()$board, "ALL")
      if (board_chosen && nrow(pts) > 0) {
        leafletProxy("map") |>
          flyToBounds(
            min(pts$longitude), min(pts$latitude),
            max(pts$longitude), max(pts$latitude),
            # Some boards have a single school on the map; without a cap,
            # fitting that one point would zoom in as far as Leaflet can.
            options = list(maxZoom = MAP_SEARCH_ZOOM)
          )
      } else {
        leafletProxy("map") |>
          flyTo(MAP_TORONTO_VIEW$lng, MAP_TORONTO_VIEW$lat, MAP_TORONTO_VIEW$zoom)
      }
    })

    # "Back to Ontario": back to the province view.
    observeEvent(input$back_to_ontario, {
      leafletProxy("map") |>
        flyToBounds(
          MAP_ONTARIO_BOUNDS$lng1, MAP_ONTARIO_BOUNDS$lat1,
          MAP_ONTARIO_BOUNDS$lng2, MAP_ONTARIO_BOUNDS$lat2
        )
    })

    # Place breadcrumb (zoomed in only). Shows the selected school's city
    # while that school is on screen, otherwise the city of the school
    # nearest the map centre.
    output$breadcrumb <- renderUI({
      if (!zoomed_in()) return(NULL)
      pts <- year_points()
      centre <- input$map_center
      bounds <- input$map_bounds   # list(north, east, south, west)

      city <- NA_character_
      selected <- selected_school()
      if (nrow(selected) == 1 && !is.null(bounds)) {
        on_screen <- selected$latitude  >= bounds$south && selected$latitude  <= bounds$north &&
                     selected$longitude >= bounds$west  && selected$longitude <= bounds$east
        if (on_screen) city <- selected$city
      }
      if (is.na(city)) city <- map_nearest_city(pts, centre$lng, centre$lat)

      if (is.na(city)) return(NULL)
      div(class = "atlas-map-breadcrumb", city)
    })

    # Redraw only the school layer, so the view stays where the user left it.
    # Re-runs when the schools change (year_points) or the colour changes
    # (colour_by); this is the only map code the colour toggle re-runs.
    last_map_draw_key <- NULL
    observe({
      if (!is.null(app_state$active_view) && !identical(app_state$active_view, "map")) return()
      pts <- year_points()
      draw_key <- list(year = app_state$year, filters = place_filters(), colour_by = colour_by())
      if (identical(draw_key, last_map_draw_key)) return()
      last_map_draw_key <<- draw_key

      # Some filter combinations match no schools; leave the map empty.
      if (nrow(pts) == 0) {
        leafletProxy("map") |> clearGroup("schools")
        return()
      }

      # Copy the selected measure into generic `value` / `fill` columns.
      column <- MAP_MEASURE_COLUMNS[[colour_by()]]
      pts$value <- pts[[column]]
      pts$fill  <- pts[[paste0(column, "_fill")]]

      leafletProxy("map", data = pts) |>
        clearGroup("schools") |>
        addCircleMarkers(
          lng = ~longitude, lat = ~latitude,
          group = "schools",
          layerId = ~id,   # a click reports this id (input$map_marker_click$id)
          radius = 4,
          fillColor = ~fill, fillOpacity = 1,
          color = "#FFFFFF", weight = 1, opacity = 1,
          # Each marker carries its value so the cluster icon can take the median.
          options = pathOptions(shareValue = ~value),
          clusterOptions = markerClusterOptions(
            iconCreateFunction = map_cluster_icon_js(),
            disableClusteringAtZoom = MAP_DOTS_ZOOM,
            # Smaller than the default 80px so the province view shows
            # regional clusters instead of a few giant ones.
            maxClusterRadius = 40,
            spiderfyOnMaxZoom = FALSE,
            showCoverageOnHover = FALSE,
            animate = FALSE,
            animateAddingMarkers = FALSE,
            removeOutsideVisibleBounds = TRUE,
            chunkedLoading = TRUE
          )
        )
    })
  })
}
