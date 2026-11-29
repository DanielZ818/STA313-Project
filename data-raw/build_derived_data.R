# Offline data preparation pipeline for Ontario School Atlas
# Run from the app_code/ root: Rscript data-raw/build_derived_data.R
# Reads:  cleaned_data/ont-school-demo-info-cleaned.csv
# Writes: data/schools.rds, data/board_medians.rds, data/matching_pool.rds

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})

input_csv <- file.path("cleaned_data", "ont-school-demo-info-cleaned.csv")
out_dir <- "data"

if (!file.exists(input_csv)) {
  stop("Input CSV not found: ", input_csv, ". Run this script from Project/app_code/.")
}
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

raw <- read_csv(
  input_csv,
  col_types = cols(
    year = col_character(),
    board_number = col_character(),
    board_name = col_character(),
    board_type = col_character(),
    school_number = col_character(),
    school_name = col_character(),
    school_type = col_character(),
    school_special_condition_code = col_character(),
    school_level = col_character(),
    school_language = col_character(),
    grade_range = col_character(),
    street = col_character(),
    municipality = col_character(),
    city = col_character(),
    postal_code = col_character(),
    enrolment = col_character(),
    latitude = col_double(),
    longitude = col_double(),
    enrolment_status = col_character(),
    .default = col_double()
  ),
  na = c("", "NA")
)

stopifnot(nrow(raw) == 39072L)

format_year_short <- function(yr) {
  # "2024-2025" -> "2024–25" (en-dash)
  str_replace(yr, "^(\\d{4})-\\d{2}(\\d{2})$", "\\1\u2013\\2")
}

schools <- raw |>
  transmute(
    year = year,
    year_short = format_year_short(year),
    board_number = board_number,
    board_name = board_name,
    board_type = board_type,
    school_number = school_number,
    school_name = school_name,
    school_type = school_type,
    special_condition = school_special_condition_code,
    school_level = school_level,
    school_language = school_language,
    grade_range = grade_range,
    street = street,
    municipality = municipality,
    city = city,
    postal_code = postal_code,
    latitude = latitude,
    longitude = longitude,
    has_coords = !is.na(latitude) & !is.na(longitude),
    enrolment_raw = enrolment,
    enrolment = if_else(
      enrolment_status == "reported" & str_detect(coalesce(enrolment, ""), "^[0-9]+(\\.[0-9]+)?$"),
      suppressWarnings(as.numeric(enrolment)),
      NA_real_
    ),
    enrolment_status = enrolment_status,
    pct_not_english = percentage_of_students_whose_first_language_is_not_english,
    pct_not_french = percentage_of_students_whose_first_language_is_not_french,
    pct_new_non_english = percentage_of_students_who_are_new_to_canada_from_a_non_english_speaking_country,
    pct_new_non_french = percentage_of_students_who_are_new_to_canada_from_a_non_french_speaking_country,
    pct_special_ed = percentage_of_students_receiving_special_education_services,
    pct_gifted = percentage_of_students_identified_as_gifted,
    pct_low_income = percentage_of_school_aged_children_who_live_in_low_income_households,
    pct_no_credential = percentage_of_students_whose_parents_have_no_degree_diploma_or_certificate,
    pct_g3_reading = percentage_of_grade_3_students_achieving_the_provincial_standard_in_reading,
    pct_g3_writing = percentage_of_grade_3_students_achieving_the_provincial_standard_in_writing,
    pct_g3_math = percentage_of_grade_3_students_achieving_the_provincial_standard_in_mathematics,
    pct_g6_reading = percentage_of_grade_6_students_achieving_the_provincial_standard_in_reading,
    pct_g6_writing = percentage_of_grade_6_students_achieving_the_provincial_standard_in_writing,
    pct_g6_math = percentage_of_grade_6_students_achieving_the_provincial_standard_in_mathematics,
    pct_g9_academic_math = percentage_of_grade_9_students_achieving_the_provincial_standard_in_academic_mathematics,
    pct_g9_applied_math = percentage_of_grade_9_students_achieving_the_provincial_standard_in_applied_mathematics,
    pct_g9_math = percentage_of_grade_9_students_achieving_the_provincial_standard_in_mathematics,
    pct_g10_osslt = percentage_of_students_that_passed_the_grade_10_osslt_on_their_first_attempt,
    is_eqao_carried_forward = year %in% c("2019-2020", "2020-2021"),
    is_low_income_break = year == "2022-2023",
    is_g9_math_provisional = (year == "2023-2024") & (school_number %in% c("918997", "834718"))
  )

# Board medians by (year, board_number, school_level) for Figure 1b detail card
board_medians <- schools |>
  group_by(year, year_short, board_number, board_name, school_level) |>
  summarise(
    n_schools = n(),
    n_reported_low_income = sum(!is.na(pct_low_income)),
    n_reported_no_credential = sum(!is.na(pct_no_credential)),
    median_low_income = if (all(is.na(pct_low_income))) NA_real_ else median(pct_low_income, na.rm = TRUE),
    median_no_credential = if (all(is.na(pct_no_credential))) NA_real_ else median(pct_no_credential, na.rm = TRUE),
    .groups = "drop"
  )

# Slim matching pool for Figure 2C (community matching)
matching_pool <- schools |>
  select(
    year,
    year_short,
    school_number,
    school_name,
    board_number,
    board_name,
    school_type,
    school_level,
    grade_range,
    enrolment,
    enrolment_status,
    pct_low_income,
    pct_no_credential,
    pct_not_english
  )

saveRDS(schools, file.path(out_dir, "schools.rds"), compress = "xz")
saveRDS(board_medians, file.path(out_dir, "board_medians.rds"), compress = "xz")
saveRDS(matching_pool, file.path(out_dir, "matching_pool.rds"), compress = "xz")

# Sanity checks matching report.pdf & cleaning-summary.md
n_2425_coords <- schools |>
  filter(year == "2024-2025", has_coords) |>
  nrow()

message("Saved data/schools.rds: ", nrow(schools), " rows x ", ncol(schools), " cols")
message("Saved data/board_medians.rds: ", nrow(board_medians), " rows")
message("Saved data/matching_pool.rds: ", nrow(matching_pool), " rows")
message("2024-2025 mapped schools (has_coords == TRUE): ", n_2425_coords)
stopifnot(n_2425_coords == 4941L)
