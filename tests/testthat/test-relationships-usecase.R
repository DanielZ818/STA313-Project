suppressPackageStartupMessages({
  library(dplyr)
  library(shiny)
  library(testthat)
})

root_dir <- if (dir.exists("R")) "." else "../.."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/01_data_loader.R"))
source(file.path(root_dir, "R/02_state.R"))
source(file.path(root_dir, "R/mod_relationships.R"))

test_that("relationship scope helper keeps Ontario and filters to one board", {
  x <- data.frame(
    school_number = c("a", "b", "c"),
    board_number = c("A", "B", "A"),
    value = 1:3
  )

  expect_equal(nrow(rel_filter_scope(x, "ALL")), 3L)
  expect_equal(rel_filter_scope(x, "B")$school_number, "b")
  expect_equal(rel_filter_scope(x, c("A", "B"))$school_number,
               c("a", "b", "c"))
})

test_that("Figure 3 supports the intended elementary grades only", {
  expect_identical(names(rel_tests), c("3", "6"))
  expect_identical(unname(rel_tests[["3"]]), c("pct_g3_reading", "pct_g3_writing", "pct_g3_math"))
  expect_identical(unname(rel_tests[["6"]]), c("pct_g6_reading", "pct_g6_writing", "pct_g6_math"))
  expect_identical(rel_board_a, ATLAS_PALETTE$school_a)
  expect_identical(rel_board_b, ATLAS_PALETTE$school_b)
  expect_identical(rel_focus, ATLAS_PALETTE$focus)
})

test_that("relationship trend helper excludes missing coordinates and outcomes", {
  x <- data.frame(
    pct_low_income = c(10, NA, 30, 40, 50),
    result = c(60, 70, NA, 80, 90),
    selected = c(TRUE, TRUE, TRUE, FALSE, TRUE)
  )

  expect_equal(nrow(rel_trend_points(x, "pct_low_income")), 3L)
  expect_equal(nrow(rel_trend_points(x, "pct_low_income", selected = x$selected)), 2L)
  expect_equal(rel_trend_points(x, "pct_low_income")$pct_low_income,
               c(10, 40, 50))

  fit_data <- data.frame(
    pct_low_income = c(10, 20, 30, 40, 50, 60),
    result = c(40, 50, 60, 70, 80, 90),
    selected = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)
  )
  fit <- rel_fit_line(fit_data, "pct_low_income")
  selected_fit <- rel_fit_line(fit_data, "pct_low_income", selected = fit_data$selected)
  expect_s3_class(fit, "lm")
  expect_s3_class(selected_fit, "lm")
  expect_equal(stats::nobs(fit), 6L)
  expect_equal(stats::nobs(selected_fit), 5L)
})

test_that("relationship analysis source table is elementary only", {
  skip_if_not(file.exists(file.path(root_dir, "data", "schools.rds")))
  atlas_data <- load_atlas_data(file.path(root_dir, "data"))
  expect_true(all(atlas_data$elementary$school_level == "Elementary"))
  expect_gt(nrow(atlas_data$elementary), 30000L)
  expect_true(any(atlas_data$elementary$board_number == "B66052"))
})

relationship_fixture <- function() {
  n <- 10L
  tibble::tibble(
    year = rep("2024-2025", n),
    school_number = paste0("S", seq_len(n)),
    school_name = paste("School", seq_len(n)),
    school_level = "Elementary",
    board_number = rep(c("B1", "B2"), each = n / 2),
    board_name = rep(c("Board 1", "Board 2"), each = n / 2),
    pct_low_income = seq(.01, .10, length.out = n),
    pct_no_credential = seq(.02, .20, length.out = n),
    pct_not_english = seq(.03, .30, length.out = n),
    pct_special_ed = seq(.04, .40, length.out = n),
    pct_gifted = seq(.05, .50, length.out = n),
    pct_g3_reading = seq(.50, .90, length.out = n),
    pct_g3_writing = seq(.50, .90, length.out = n),
    pct_g3_math = seq(.50, .90, length.out = n),
    pct_g6_reading = seq(.50, .90, length.out = n),
    pct_g6_writing = seq(.50, .90, length.out = n),
    pct_g6_math = seq(.50, .90, length.out = n),
    pct_g9_math = seq(.50, .90, length.out = n),
    pct_g9_academic_math = seq(.50, .90, length.out = n),
    pct_g9_applied_math = seq(.50, .90, length.out = n),
    pct_g10_osslt = seq(.50, .90, length.out = n)
  )
}

test_that("relationships server applies scope and keeps shared year synchronized", {
  skip_if_not_installed("shiny")
  schools <- relationship_fixture()
  state <- init_app_state()
  state$active_view <- "relationships"

  testServer(
    mod_relationships_server,
    args = list(
      id = "relationships",
      app_state = state,
      atlas_data = list(schools = schools, elementary = schools)
    ),
    {
      session$setInputs(
        tab = "explore", year = "2024-2025", grade = "3",
        test = "pct_g3_reading", bg = "pct_low_income", band = c(0, 100),
        second = "none", scope = "B1", a = "B1", b = "B2",
        axis = "pct_low_income", cuts = c(5, 20), region = "ALL",
        trend = FALSE
      )
      session$flushReact()

      expect_equal(state$year, "2024-2025")
      expect_match(output$context, "2024-2025")

      session$setInputs(scope = "ALL", year = "2024-2025")
      session$flushReact()
      expect_match(output$context, "Low-income households")

      session$setInputs(tab = "boards", a = "B1", b = "B2")
      session$flushReact()
      expect_match(output$board_indicator_key$html, "Board 1", fixed = TRUE)
      expect_match(output$board_indicator_key$html, "Board 2", fixed = TRUE)

      session$setInputs(axis = "pct_no_credential")
      session$flushReact()
      expect_match(output$board_axis_note$html, "Low-income households", fixed = TRUE)

      state$rel_context$board_a <- "B2"
      session$flushReact()
    }
  )
})

test_that("Figure 3 uses ggplot2 without red-green or map-bin yellow conflicts", {
  expect_s3_class(rel_blank("No data"), "ggplot")

  r_src <- paste(readLines(file.path(root_dir, "R", "mod_relationships.R"), warn = FALSE), collapse = "\n")
  css_src <- paste(readLines(file.path(root_dir, "www", "relationships.css"), warn = FALSE), collapse = "\n")

  expect_false(grepl("graphics::plot\\(", r_src))
  expect_false(grepl("#15803D|#DC2626|#FDE725", paste(r_src, css_src), ignore.case = TRUE))
})
