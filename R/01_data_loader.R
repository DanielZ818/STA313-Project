# Data loader for precomputed .rds tables
# Owned by: Daniel (Framework).

#' Load derived .rds tables once at app startup
#'
#' @param data_dir Path to the directory containing schools.rds, board_medians.rds,
#'   matching_pool.rds, and ontario_outline.rds.
#' @return A named list with `schools`, `elementary`, `board_medians`,
#'   `matching_pool`, and `ontario_outline`.
load_atlas_data <- function(data_dir = "data") {
  paths <- list(
    schools         = file.path(data_dir, "schools.rds"),
    board_medians   = file.path(data_dir, "board_medians.rds"),
    matching_pool   = file.path(data_dir, "matching_pool.rds"),
    ontario_outline = file.path(data_dir, "ontario_outline.rds")
  )

  missing_files <- names(paths)[!file.exists(unlist(paths))]
  if (length(missing_files) > 0L) {
    stop(
      "Missing derived data files in '", data_dir, "': ",
      paste(missing_files, collapse = ", "),
      ". Run `Rscript data-raw/build_derived_data.R` (and `build_ontario_outline.R`) first."
    )
  }

  schools <- readRDS(paths$schools)
  board_medians <- readRDS(paths$board_medians)
  matching_pool <- readRDS(paths$matching_pool)
  ontario_outline <- readRDS(paths$ontario_outline)

  stopifnot(
    is.character(schools$school_number),
    is.character(schools$board_number),
    all(c("is_eqao_carried_forward", "is_low_income_break", "has_coords") %in% names(schools)),
    is.data.frame(ontario_outline),
    all(c("lng", "lat") %in% names(ontario_outline))
  )

  list(
    schools = schools,
    elementary = filter(schools, .data$school_level == "Elementary"),
    board_medians = board_medians,
    matching_pool = matching_pool,
    ontario_outline = ontario_outline
  )
}
