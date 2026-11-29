# Package installer for Ontario School Atlas
# Run from the app_code/ root: Rscript scripts/install_packages.R

required_packages <- c(
  "shiny",
  "bslib",
  "dplyr",
  "tidyr",
  "readr",
  "stringr",
  "tibble",
  "scales",
  "htmltools",
  "leaflet",
  "shinyWidgets",
  "ggplot2",
  "ggiraph",
  "plotly",
  "reactable",
  "rsconnect",
  "testthat",
  "jsonlite"
)

cran_repo <- "https://cloud.r-project.org"
installed <- rownames(installed.packages())
missing_pkgs <- setdiff(required_packages, installed)

if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = cran_repo, type = "binary")
} else {
  message("All required packages are already installed.")
}

still_missing <- setdiff(required_packages, rownames(installed.packages()))
if (length(still_missing) > 0) {
  stop("Failed to install packages: ", paste(still_missing, collapse = ", "))
}

invisible(lapply(required_packages, function(pkg) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}))

message("Verified all ", length(required_packages), " packages load cleanly.")
