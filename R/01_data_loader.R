# Data loader for precomputed .rds tables
# Owned by: Daniel (Framework).

#' Load derived .rds tables once at app startup
#'
#' @param data_dir Path to the directory containing schools.rds, board_medians.rds,
#'   and matching_pool.rds.
#' @return A named list with `schools`, `elementary`, `board_medians`, and `matching_pool`.
load_atlas_data <- function(data_dir = "data") {
  paths <- list(
    schools       = file.path(data_dir, "schools.rds"),
    board_medians = file.path(data_dir, "board_medians.rds"),
    matching_pool = file.path(data_dir, "matching_pool.rds")
  )

  missing_files <- names(paths)[!file.exists(unlist(paths))]
  if (length(missing_files) > 0L) {
    stop(
      "Missing derived data files in '", data_dir, "': ",
      paste(missing_files, collapse = ", "),
      ". Run `Rscript data-raw/build_derived_data.R` first."
    )
  }

  schools <- readRDS(paths$schools)
  board_medians <- readRDS(paths$board_medians)
  matching_pool <- readRDS(paths$matching_pool)

  stopifnot(
    is.character(schools$school_number),
    is.character(schools$board_number),
    all(c("is_eqao_carried_forward", "is_low_income_break", "has_coords") %in% names(schools))
  )

  list(
    schools = schools,
    elementary = filter(schools, .data$school_level == "Elementary"),
    board_medians = board_medians,
    matching_pool = matching_pool
  )
}
