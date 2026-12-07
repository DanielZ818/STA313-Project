suppressPackageStartupMessages({
  library(testthat)
  library(shiny)
  library(dplyr)
  library(tibble)
  library(reactable)
  library(scales)
})
root_dir <- if (dir.exists("R")) "." else "../.."
source(file.path(root_dir, "R/00_config.R"))
source(file.path(root_dir, "R/02_state.R"))
source(file.path(root_dir, "R/03_utils_format.R"))
source(file.path(root_dir, "R/mod_matcher.R"))
test_that("matcher ranks selected-factor gaps, signs differences, and shares ties", {
  matches <- rank_similar_schools(
    tibble(
      year = c(rep("2024-2025", 6), "2023-2024", "2024-2025"),
      school_number = c("anchor", "same", "income-close", "education-close", "missing", "other-board", "other-year", "other-grade"),
      school_name = c("Anchor", "Same", "Income close", "Education close", "Missing", "Other board", "Other year", "Other grade"),
      board_number = c(rep("B1", 5), "B2", "B1", "B1"),
      board_name = c(rep("Board 1", 5), "Board 2", "Board 1", "Board 1"),
      grade_range = c(rep("JK-6", 7), "7-8"),
      pct_low_income = c(.10, .10, .20, .10, .10, .10, .10, .10),
      pct_no_credential = c(.20, .20, .20, .30, NA, .20, .20, .20),
      pct_not_english = rep(.30, 8)
    ),
    "anchor", "2024-2025",
    c("pct_low_income", "pct_no_credential", "pct_not_english")
  )
  expect_equal(matches$school_number, c("same", "education-close", "income-close"))
  expect_equal(matches$rank, c(1L, 2L, 2L))
  expect_equal(matches$diff_low_income, c(0, 0, .10))
  expect_equal(matches$diff_no_credential, c(0, .10, 0))
  expect_equal(matches$diff_not_english, c(0, 0, 0))
  expect_equal(matches$avg_gap, c(0, 1 / 30, 1 / 30))
})

test_that("matcher uses only selected factors and excludes missing values", {
  fixture <- tibble(
    year = c(rep("2024-2025", 6), "2023-2024", "2024-2025"),
    school_number = c("anchor", "same", "income-close", "education-close", "missing", "other-board", "other-year", "other-grade"),
    school_name = c("Anchor", "Same", "Income close", "Education close", "Missing", "Other board", "Other year", "Other grade"),
    board_number = c(rep("B1", 5), "B2", "B1", "B1"),
    board_name = c(rep("Board 1", 5), "Board 2", "Board 1", "Board 1"),
    grade_range = c(rep("JK-6", 7), "7-8"),
    pct_low_income = c(.10, .10, .20, .10, .10, .10, .10, .10),
    pct_no_credential = c(.20, .20, .20, .30, NA, .20, .20, .20),
    pct_not_english = rep(.30, 8)
  )
  low_income <- rank_similar_schools(fixture, "anchor", "2024-2025", "pct_low_income")
  expect_true("missing" %in% low_income$school_number)
  expect_equal(low_income$school_number[[1]], "education-close")
  expect_equal(low_income$avg_gap[low_income$school_number == "missing"], 0)
  no_credential <- rank_similar_schools(fixture, "anchor", "2024-2025", "pct_no_credential")
  expect_false("missing" %in% no_credential$school_number)
  expect_equal(no_credential$school_number[[1]], "income-close")
})

test_that("matcher returns no rows for unusable factor selections or anchor data", {
  fixture <- tibble(
    year = "2024-2025", school_number = "anchor", school_name = "Anchor",
    board_number = "B1", board_name = "Board 1", grade_range = "JK-6",
    pct_low_income = .1, pct_no_credential = .2, pct_not_english = .3
  )
  expect_equal(nrow(rank_similar_schools(fixture, "anchor", "2024-2025", "not_a_factor")), 0L)
  fixture$pct_low_income[1] <- NA_real_
  expect_equal(nrow(rank_similar_schools(fixture, "anchor", "2024-2025", "pct_low_income")), 0L)
  expect_equal(nrow(rank_similar_schools(fixture, "does-not-exist", "2024-2025")), 0L)
})

test_that("source school directory is year-filtered and alphabetized by name", {
  schools <- tibble(
    school_number = c("2", "1", "3"),
    school_name = c("Zeta School", "Alpha School", "Apex School"),
    board_name = c("Board Z", "Board A", "Board A"),
    school_type = c("Public", "Catholic", "Public"),
    school_level = c("Secondary", "Elementary", "Elementary"),
    grade_range = c("9-12", "JK-6", "JK-8"),
    year = c("2024-2025", "2024-2025", "2023-2024"),
    enrolment = c(200, 150, 100),
    enrolment_status = c("reported", "reported", "reported"),
    pct_low_income = c(.2, .1, .3),
    pct_no_credential = c(.4, .2, .5),
    pct_not_english = c(.1, .05, .2)
  )

  directory <- school_directory_rows(schools, "2024-2025")
  expect_equal(directory$school_number, c("1", "2"))
  expect_equal(directory$school_name, c("Alpha School", "Zeta School"))
  expect_equal(directory$board_name, c("Board A", "Board Z"))
  expect_equal(directory$school_type, c("Catholic", "Public"))
  expect_equal(directory$enrolment, c("150", "200"))
  expect_equal(directory$low_income, c("10%", "20%"))
})


make_matcher_data <- function() {
  schools <- tibble(
    school_number = c("anchor", "same"), year = rep("2024-2025", 2),
    school_name = c("Anchor", "Same"), board_number = rep("B1", 2),
    board_name = rep("Board 1", 2), school_type = rep("Public", 2),
    school_level = rep("Elementary", 2), grade_range = rep("JK-6", 2),
    enrolment = c(100, 120), enrolment_status = rep("reported", 2),
    pct_low_income = c(.10, .10), pct_no_credential = c(.20, .20),
    pct_not_english = c(.30, .30)
  )
  list(schools = schools, matching_pool = tibble(
    year = c(rep("2024-2025", 6), "2023-2024", "2024-2025"),
    school_number = c("anchor", "same", "income-close", "education-close", "missing", "other-board", "other-year", "other-grade"),
    school_name = c("Anchor", "Same", "Income close", "Education close", "Missing", "Other board", "Other year", "Other grade"),
    board_number = c(rep("B1", 5), "B2", "B1", "B1"), board_name = c(rep("Board 1", 5), "Board 2", "Board 1", "Board 1"),
    grade_range = c(rep("JK-6", 7), "7-8"), pct_low_income = c(.1,.1,.2,.1,.1,.1,.1,.1), pct_no_credential = c(.2,.2,.2,.3,NA,.2,.2,.2), pct_not_english = rep(.3,8)
  ))
}

test_that("matcher confirmation replaces either school and returns to compare", {
  for (target in c("A", "B")) {
    state <- reactiveValues(
      active_view = "match", view_history = "compare", year = "2024-2025",
      school_a_id = if (target == "A") "income-close" else "anchor",
      school_b_id = "same", change_target = target
    )
    testServer(mod_matcher_server, args = list(id = "match", app_state = state, atlas_data = make_matcher_data()), {
      # Reactable reports selected rows as 1-based original row indexes.
      session$setInputs(
        factors = c("pct_low_income", "pct_no_credential", "pct_not_english"),
        `match_table__reactable__selected` = 1
      )
      session$setInputs(confirm_match = 1)
      session$flushReact()
      expect_equal(state$active_view, "compare")
      if (target == "A") {
        expect_equal(state$school_a_id, "anchor")
        expect_equal(state$school_b_id, "same")
      } else {
        expect_equal(state$school_b_id, "same")
        expect_equal(state$school_a_id, "anchor")
      }
    })
  }
})

test_that("source-school directory selection replaces School A and keeps School B", {
  data <- make_matcher_data()
  state <- reactiveValues(
    active_view = "match", view_history = "compare", year = "2024-2025",
    school_a_id = "anchor", school_b_id = "same", change_target = "A"
  )

  testServer(mod_matcher_server, args = list(id = "match", app_state = state, atlas_data = data), {
    expect_true(is.list(output$workflow))
    expect_true(is.character(output$school_directory))
    session$setInputs(`school_directory__reactable__selected` = 2L)
    session$setInputs(confirm_directory_school = 1)
    session$flushReact()
    expect_equal(state$school_a_id, "same")
    expect_equal(state$school_b_id, "same")
    expect_equal(state$active_view, "compare")
  })
})

test_that("source-school directory selection replaces School A and keeps School B", {
  data <- make_matcher_data()
  state <- reactiveValues(
    active_view = "match", view_history = "compare", year = "2024-2025",
    school_a_id = "anchor", school_b_id = "same", change_target = "A"
  )

  testServer(mod_matcher_server, args = list(id = "match", app_state = state, atlas_data = data), {
    expect_true(is.list(output$workflow))
    expect_true(is.character(output$school_directory))
    session$setInputs(`school_directory__reactable__selected` = 2L)
    session$setInputs(confirm_directory_school = 1)
    session$flushReact()
    expect_equal(state$school_a_id, "same")
    expect_equal(state$school_b_id, "same")
    expect_equal(state$active_view, "compare")
  })
})


