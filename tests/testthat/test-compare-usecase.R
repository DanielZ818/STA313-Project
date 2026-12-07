suppressPackageStartupMessages({
  library(testthat)
  library(shiny)
  library(dplyr)
  library(tibble)
  library(scales)
  library(reactable)
})

root_dir <- if (dir.exists("R")) "." else "../.."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/01_data_loader.R"))
source(file.path(root_dir, "R/02_state.R"))
source(file.path(root_dir, "R/03_utils_format.R"))
source(file.path(root_dir, "R/mod_compare_trends.R"))

test_that("comparison rows and largest gap preserve report semantics", {
  a <- tibble(pct_low_income = .10, pct_no_credential = .20)
  b <- tibble(pct_low_income = .25, pct_no_credential = .15)

  rows <- compare_rows_for_records(
    a, b, c("pct_low_income", "pct_no_credential")
  )

  expect_equal(rows$diff, c(.15, -.05))
  largest <- compare_largest_gap(rows)
  expect_equal(largest$measure, "School-aged children in low-income households")
  expect_equal(largest$gap, .15)
  expect_identical(largest$direction, "higher at School B")

  equal <- compare_rows_for_records(a, a, c("pct_low_income", "pct_no_credential"))
  expect_null(compare_largest_gap(equal))
})

test_that("comparison headers flag the selected year and source break", {
  headers <- compare_year_headers("2022-2023", "pct_low_income")
  expect_match(headers[[6]], "2022")
  expect_match(headers[[6]], "\\*")
  expect_match(headers[[8]], "2024")

  enrolment_headers <- compare_year_headers("2024-2025", "enrolment")
  expect_false(any(grepl("*", enrolment_headers, fixed = TRUE)))
  expect_match(enrolment_headers[[8]], ">")
})

test_that("comparison strip preserves suppressed enrolment status", {
  expect_equal(
    compare_strip_text(c(175, NA, NA), c("reported", "suppressed", "unavailable"), "enrolment"),
    c("175", "Suppressed (SP)", "No data")
  )
  expect_equal(compare_strip_text(c(.1, NA), measure = "pct_low_income"), c("10%", "No data"))
})

test_that("both Step 2 dot-pair charts explain their marker shapes", {
  ui <- as.character(compare_tabs_ui(NS("compare"), TRUE))

  expect_equal(
    length(regmatches(ui, gregexpr("Circle = School A", ui, fixed = TRUE))[[1]]),
    2L
  )
  expect_equal(
    length(regmatches(ui, gregexpr("diamond = School B", ui, fixed = TRUE))[[1]]),
    2L
  )
  expect_equal(
    length(regmatches(ui, gregexpr("vertical tick = School A board median", ui, fixed = TRUE))[[1]]),
    2L
  )
})

test_that("the board median table header fits its allocated column", {
  expect_identical(compare_table_board_median_name, "School A board median")
  expect_gte(compare_table_board_median_min_width, 200)
})

test_that("secondary comparisons keep background and enrolment but omit achievement", {
  elementary <- tibble(school_level = "Elementary")
  secondary <- tibble(school_level = "Secondary")

  expect_true(compare_achievement_available(elementary, elementary))
  expect_false(compare_achievement_available(secondary, elementary))
  expect_identical(
    unname(compare_strip_choices_for_level(FALSE)),
    unname(compare_strip_choices[1:5])
  )

  ui <- as.character(compare_tabs_ui(NS("compare"), FALSE))
  actions <- as.character(compare_actions_ui(NS("compare"), FALSE))
  expect_match(ui, "Student background")
  expect_match(ui, "Over time")
  expect_false(grepl("Achievement|Grade 3|Grade 6", ui))
  expect_false(grepl("Explore trends|Explore relationship", actions))
  expect_match(actions, "compare-year")
})

test_that("trend segments mark carried-forward assessment years as dashed", {
  rows <- tibble(
    year_index = rep(1:4, 2),
    role = rep(c("A", "B"), each = 4),
    value = rep(c(50, 50, 55, 60), 2),
    carried = rep(c(FALSE, TRUE, TRUE, FALSE), 2)
  )

  segments <- compare_trend_segments(rows)
  expect_equal(nrow(segments), 6L)
  expect_true(all(segments$line_type[segments$x %in% c(1, 2)] == "dashed"))
  expect_true(all(segments$line_type[segments$x == 3] == "dashed"))
})

comparison_fixture <- function() {
  years <- ATLAS_YEARS
  one_school <- function(id, name, board, income_shift = 0) {
    tibble(
      school_number = id,
      school_name = name,
      board_number = board,
      board_name = paste0("Board ", board),
      school_type = "Public",
      school_level = "Elementary",
      grade_range = "JK-6",
      year = years,
      enrolment = c(100, 110, NA, 130, 140, 150, 160, 170),
      enrolment_status = c("reported", "reported", "suppressed", "reported", "reported", "reported", "reported", "reported"),
      pct_low_income = pmin(.95, c(.10, .11, .12, .13, .14, .15, .16, .17) + income_shift),
      pct_no_credential = c(.20, .20, .21, .21, .22, .22, .23, .23),
      pct_special_ed = c(.10, .10, .10, .11, .11, .11, .12, .12),
      pct_gifted = c(.01, .01, .02, .02, .02, .03, .03, .03),
      pct_g3_reading = c(.60, .61, .62, .63, .64, .65, .66, .67),
      pct_g3_writing = c(.55, .56, .57, .58, .59, .60, .61, .62),
      pct_g3_math = c(.58, .59, .60, .61, .62, .63, .64, .65),
      pct_g6_reading = c(.70, .71, .72, .73, .74, .75, .76, .77),
      pct_g6_writing = c(.65, .66, .67, .68, .69, .70, .71, .72),
      pct_g6_math = c(.68, .69, .70, .71, .72, .73, .74, .75),
      is_eqao_carried_forward = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE),
      is_low_income_break = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
    )
  }

  list(schools = bind_rows(
    one_school("A", "School A", "1"),
    one_school("B", "School B", "1", .02)
  ))
}

test_that("comparison server synchronizes year and renders comparison outputs", {
  state <- init_app_state()
  data <- load_atlas_data(file.path(root_dir, "data"))

  testServer(
    mod_compare_trends_server,
    args = list(id = "compare", app_state = state, atlas_data = data),
    {
      session$setInputs(
        year = "2023-2024",
        strip_measure = "enrolment",
        ach_grade = "both"
      )
      session$flushReact()

      expect_equal(state$year, "2023-2024")
      expect_true(is.list(output$school_cards))
      expect_true(is.character(output$background_table))
      expect_true(is.character(output$achievement_table))
      expect_true(is.character(output$year_strip))

      session$setInputs(year = "2024-2025")
      session$flushReact()
      expect_equal(state$year, "2024-2025")
    }
  )
})
