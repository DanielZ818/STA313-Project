# Offline Ontario boundary preparation for Figure 1 (Ontario School Atlas)
# Run from the app_code/ root: Rscript data-raw/build_ontario_outline.R
# Writes: data/ontario_outline.rds (plain data.frame with lng, lat, NA-separated rings)

suppressPackageStartupMessages({
  library(sf)
})

out_path <- file.path("data", "ontario_outline.rds")
if (!dir.exists("data")) {
  dir.create("data", recursive = TRUE)
}

urls <- c(
  "https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_10m_admin_1_states_provinces.geojson",
  "https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_50m_admin_1_states_provinces.geojson"
)

tmp_geojson <- tempfile(fileext = ".geojson")
downloaded <- FALSE

for (u in urls) {
  message("Trying Natural Earth source: ", basename(u))
  status <- tryCatch(
    utils::download.file(u, destfile = tmp_geojson, mode = "wb", quiet = TRUE),
    error = function(e) 1L
  )
  if (identical(status, 0L) && file.exists(tmp_geojson) && file.info(tmp_geojson)$size > 10000) {
    downloaded <- TRUE
    break
  }
}

if (!downloaded) {
  stop("Failed to download Natural Earth Admin-1 GeoJSON from available URLs.")
}

admin1 <- sf::st_read(tmp_geojson, quiet = TRUE)

ontario <- admin1[
  (!is.na(admin1$iso_3166_2) & admin1$iso_3166_2 == "CA-ON") |
    (!is.na(admin1$name) & admin1$name == "Ontario" & !is.na(admin1$admin) & admin1$admin == "Canada"),
]

if (nrow(ontario) == 0L) {
  stop("Could not locate Ontario (CA-ON) in downloaded Natural Earth dataset.")
}

ontario <- sf::st_make_valid(ontario) |>
  sf::st_transform(3347L) # Statistics Canada Lambert (meters)

# Gentle 250m simplification keeps Great Lakes, Toronto & Ottawa shorelines crisp
ontario_simp <- sf::st_simplify(ontario, dTolerance = 250, preserveTopology = TRUE) |>
  sf::st_make_valid() |>
  sf::st_transform(4326L)

polys <- suppressWarnings(sf::st_cast(ontario_simp, "POLYGON"))
polys <- polys[!sf::st_is_empty(polys), ]

ring_dfs <- lapply(seq_len(nrow(polys)), function(i) {
  coords <- sf::st_coordinates(polys[i, ])
  # Keep exterior ring (L1 == 1); drop tiny slivers (< 4 vertices)
  outer <- coords[coords[, "L1"] == 1L, c("X", "Y"), drop = FALSE]
  if (nrow(outer) < 4L) {
    return(NULL)
  }
  data.frame(
    lng = as.numeric(outer[, 1L]),
    lat = as.numeric(outer[, 2L])
  )
})
ring_dfs <- Filter(Negate(is.null), ring_dfs)

if (length(ring_dfs) == 0L) {
  stop("No valid polygon rings extracted for Ontario.")
}

sep <- data.frame(lng = NA_real_, lat = NA_real_)
parts <- vector("list", length(ring_dfs) * 2L - 1L)
for (i in seq_along(ring_dfs)) {
  parts[[2L * i - 1L]] <- ring_dfs[[i]]
  if (i < length(ring_dfs)) {
    parts[[2L * i]] <- sep
  }
}

ontario_outline <- do.call(rbind, parts)
rownames(ontario_outline) <- NULL

saveRDS(ontario_outline, out_path, compress = "xz")

message(
  "Saved ", out_path, ": ",
  nrow(ontario_outline), " rows (", length(ring_dfs), " rings), ",
  round(file.info(out_path)$size / 1024, 1), " KB"
)
message(
  "Bounds: lng [", round(min(ontario_outline$lng, na.rm = TRUE), 3), ", ",
  round(max(ontario_outline$lng, na.rm = TRUE), 3), "], lat [",
  round(min(ontario_outline$lat, na.rm = TRUE), 3), ", ",
  round(max(ontario_outline$lat, na.rm = TRUE), 3), "]"
)
