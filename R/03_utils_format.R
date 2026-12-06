# Shared formatting and lookup helpers
# Owned by: Daniel (Framework).

#' Format a 0-1 proportion as a whole percentage string (e.g. 0.15 -> "15%")
#'
#' @param x Numeric vector on 0-1 scale.
#' @param na_label Label used when `x` is NA.
#' @return Character vector.
fmt_pct <- function(x, na_label = "No data") {
  out <- rep(na_label, length(x))
  ok <- !is.na(x)
  out[ok] <- paste0(round(x[ok] * 100), "%")
  out
}

#' Format a 0-1 difference as signed percentage points (e.g. -0.10 -> "-10 pp")
#'
#' @param diff_val Numeric difference (B - A) on 0-1 scale.
#' @param digits Decimal places (0 for whole pp, 1 for matching average gap).
#' @param signed Logical; prefix positive values with `+` when TRUE.
#' @param na_label Label used when `diff_val` is NA.
#' @return Character vector.
fmt_pp_diff <- function(diff_val, digits = 0L, signed = TRUE, na_label = "No data") {
  out <- rep(na_label, length(diff_val))
  ok <- !is.na(diff_val)
  pp <- round(diff_val[ok] * 100, digits)
  fmt_str <- paste0("%.", digits, "f")
  formatted <- sprintf(fmt_str, pp)
  if (isTRUE(signed)) {
    formatted <- ifelse(pp > 0, paste0("+", formatted), formatted)
  }
  out[ok] <- paste0(formatted, " pp")
  out
}

#' Format school enrolment honouring suppression and unavailability flags
#'
#' @param enrolment Numeric enrolment count (NA when suppressed/unavailable).
#' @param enrolment_status Character status: "reported", "suppressed", or "unavailable".
#' @return Character vector.
fmt_enrolment <- function(enrolment, enrolment_status) {
  case_when(
    enrolment_status == "reported" & !is.na(enrolment) ~ comma(round(enrolment)),
    enrolment_status == "suppressed" ~ "Suppressed (SP)",
    TRUE ~ "No data"
  )
}

#' Convert a dataset year ("2024-2025") to display form ("2024–25")
#'
#' @param year Character vector of school years.
#' @return Character vector.
fmt_year_short <- function(year) {
  mapped <- unname(ATLAS_YEAR_LABELS[as.character(year)])
  ifelse(is.na(mapped), as.character(year), mapped)
}

#' Format a school year for plain-text outputs that must remain ASCII-safe.
#'
#' RenderText outputs are consumed by browsers and screen readers. Keeping the
#' separator ASCII avoids exposing R's Unicode code-point fallback (for example
#' `<U+2013>`) when the runtime locale is not UTF-8.
#'
#' @param year Character vector such as "2024-2025".
#' @return Character vector such as "2024-25".
fmt_year_short_ascii <- function(year) {
  year <- as.character(year)
  sub("^(\\d{4})-\\d{2}(\\d{2})$", "\\1-\\2", year)
}

#' Fetch a single school's row for a given school_number and year
#'
#' @param schools Data frame (e.g. `atlas_data$schools`).
#' @param school_id Character `school_number`.
#' @param year Character school year.
#' @return A 1-row (or 0-row if absent) tibble/data.frame.
get_school_record <- function(schools, school_id, year) {
  target_school <- as.character(school_id)
  target_year <- as.character(year)
  filter(
    schools,
    .data$school_number == .env$target_school,
    .data$year == .env$target_year
  ) |>
    slice_head(n = 1L)
}

#' Fetch board median row matching a school's year, board, and school level
#'
#' @param board_medians Data frame (`atlas_data$board_medians`).
#' @param board_number Character `board_number`.
#' @param school_level Character `"Elementary"` or `"Secondary"`.
#' @param year Character school year.
#' @return A 1-row (or 0-row) tibble/data.frame.
get_board_median <- function(board_medians, board_number, school_level, year) {
  target_board <- as.character(board_number)
  target_level <- as.character(school_level)
  target_year <- as.character(year)
  filter(
    board_medians,
    .data$board_number == .env$target_board,
    .data$school_level == .env$target_level,
    .data$year == .env$target_year
  ) |>
    slice_head(n = 1L)
}
