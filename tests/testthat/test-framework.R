suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(scales)
})

root_dir <- if (dir.exists("R")) "." else "../.."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/01_data_loader.R"))
source(file.path(root_dir, "R/03_utils_format.R"))
source(file.path(root_dir, "R/mod_matcher.R"))
source(file.path(root_dir, "R/mod_map.R"))

atlas_data <- load_atlas_data(file.path(root_dir, "data"))

test_that("derived .rds tables load with expected counts and leading zeroes", {
  expect_equal(nrow(atlas_data$schools), 39072L)
  expect_true(is.character(atlas_data$schools$school_number))
  expect_true(is.character(atlas_data$schools$board_number))

  n_mapped_2425 <- atlas_data$schools |>
    filter(.data$year == "2024-2025", .data$has_coords) |>
    nrow()
  expect_equal(n_mapped_2425, 4941L)

  agincourt <- get_school_record(atlas_data$schools, "004499", "2024-2025")
  expect_equal(nrow(agincourt), 1L)
  expect_equal(agincourt$school_name, "Agincourt Junior Public School")
  expect_equal(agincourt$board_number, "B66052")

  expect_true(all(atlas_data$elementary$school_level == "Elementary"))
  expect_equal(nrow(atlas_data$elementary), 31918L)

  expect_s3_class(atlas_data$ontario_outline, "data.frame")
  expect_equal(names(atlas_data$ontario_outline), c("lng", "lat"))
  expect_gt(nrow(atlas_data$ontario_outline), 100L)
  expect_true(all(range(atlas_data$ontario_outline$lng, na.rm = TRUE) >= c(-96, -96)))
  expect_true(all(range(atlas_data$ontario_outline$lng, na.rm = TRUE) <= c(-74, -74)))
  expect_true(all(range(atlas_data$ontario_outline$lat, na.rm = TRUE) >= c(41, 41)))
  expect_true(all(range(atlas_data$ontario_outline$lat, na.rm = TRUE) <= c(57, 57)))
})

test_that("board_medians returns valid medians for Toronto DSB Elementary", {
  bm <- get_board_median(atlas_data$board_medians, "B66052", "Elementary", "2024-2025")
  expect_equal(nrow(bm), 1L)
  expect_true(bm$median_low_income > 0 && bm$median_low_income < 1)
  expect_true(bm$n_schools > 400L)
})

test_that("map boundary styling keeps administrative lines visible beneath Ontario", {
  expect_equal(MAP_ONTARIO_FILL_OPACITY, 0.65)
  expect_equal(MAP_ONTARIO_OUTLINE_WEIGHT, 1.5)
  expect_identical(MAP_ONTARIO_OUTLINE_COLOUR, "#75817B")
  expect_equal(MAP_REFERENCE_TILE_OPTIONS$maxNativeZoom, 16)
  expect_identical(MAP_REFERENCE_TILE_OPTIONS$updateWhenIdle, FALSE)
  expect_equal(MAP_REFERENCE_TILE_OPTIONS$keepBuffer, 4)
})

test_that("selected-school canvas pane lets clicks pass through to school dots", {
  css <- paste(readLines(file.path(root_dir, "www", "map.css"), warn = FALSE), collapse = "\n")

  expect_match(
    css,
    "leaflet-selected_school-pane[[:space:]]+canvas[[:space:]]*\\{[^}]*pointer-events:[[:space:]]*none;",
    perl = TRUE
  )
})

test_that("map restricts panning to Ontario context and scales zoomed-in dots", {
  expect_lt(MAP_MAX_BOUNDS$lng1, MAP_ONTARIO_BOUNDS$lng1)
  expect_gt(MAP_MAX_BOUNDS$lng2, MAP_ONTARIO_BOUNDS$lng2)
  expect_lt(MAP_MAX_BOUNDS$lat1, MAP_ONTARIO_BOUNDS$lat1)
  expect_gt(MAP_MAX_BOUNDS$lat2, MAP_ONTARIO_BOUNDS$lat2)

  js <- paste(readLines(file.path(root_dir, "www", "leaflet_clusters.js"), warn = FALSE), collapse = "\n")
  expect_match(js, "window\\.atlasDotRadius", perl = TRUE)
  expect_match(js, "window\\.atlasBindZoomDotScaling", perl = TRUE)

  css <- paste(readLines(file.path(root_dir, "www", "map.css"), warn = FALSE), collapse = "\n")
  expect_match(
    css,
    "atlas-map-filters[[:space:]]+\\.selectize-input[[:space:]]*>[[:space:]]*input[[:space:]]*\\{[^}]*caret-color:[[:space:]]*transparent;",
    perl = TRUE
  )
})

test_that("map timeline year dots stack above the shiny slider track", {
  css <- paste(readLines(file.path(root_dir, "www", "map.css"), warn = FALSE), collapse = "\n")

  expect_match(css, "irs--shiny \\.irs-bar[[:space:]]*\\{[^}]*z-index:[[:space:]]*0;", perl = TRUE)
  expect_match(css, "irs--shiny \\.irs-grid[[:space:]]*\\{[^}]*z-index:[[:space:]]*2;", perl = TRUE)
  expect_match(css, "irs--shiny \\.irs-grid-pol[[:space:]]*\\{[^}]*z-index:[[:space:]]*3;", perl = TRUE)
})

test_that("formatters and binner handle 0-1 scale, NA, and SP properly", {
  expect_equal(fmt_pct(c(0.15, NA, 0)), c("15%", "No data", "0%"))
  expect_equal(fmt_pp_diff(c(-0.10, 0.05, 0, NA)), c("-10 pp", "+5 pp", "0 pp", "No data"))
  expect_equal(fmt_pp_diff(0.0167, digits = 1L, signed = FALSE), "1.7 pp")
  expect_equal(fmt_year_short_ascii(c("2024-2025", "2019-2020")), c("2024-25", "2019-20"))
  expect_equal(
    fmt_enrolment(c(175, NA, NA), c("reported", "suppressed", "unavailable")),
    c("175", "Suppressed (SP)", "No data")
  )

  bins <- bin_background_share(c(0.04, 0.05, 0.15, 0.20, NA))
  expect_equal(
    as.character(bins),
    c("Below 5%", "5 to under 10%", "10 to under 20%", "20% or more", "No reported value")
  )
  expect_equal(
    map_key_note(FALSE),
    c("Number = schools in cluster", "Colour = median of schools in this cluster")
  )
  expect_equal(
    map_key_note(TRUE),
    c("One dot = one school", "Colour = school's reported value")
  )
})

test_that("rank_similar_schools ranks North Agincourt #1 for Agincourt in 2024-2025", {
  matches <- rank_similar_schools(
    matching_pool = atlas_data$matching_pool,
    anchor_school_id = "004499",
    year = "2024-2025"
  )
  expect_gt(nrow(matches), 0L)
  expect_equal(matches$rank[[1L]], 1L)
  expect_equal(matches$school_number[[1L]], "403075")
  expect_equal(matches$school_name[[1L]], "North Agincourt Junior Public School")
  expect_equal(matches$avg_gap[[1L]], 0)
})
