# Shared visual tokens, scales, labels, and ggplot theme for Ontario School Atlas
# Owned by: Daniel (Framework). Coordinate changes with the team before editing.

ATLAS_DEFAULT_YEAR <- "2024-2025"
ATLAS_DEFAULT_SCHOOL_A <- "004499" # Agincourt Junior Public School (Toronto DSB)
ATLAS_DEFAULT_SCHOOL_B <- "403075" # North Agincourt Junior Public School (Toronto DSB)
ATLAS_DEFAULT_BOARD_A <- "B66052"  # Toronto DSB
ATLAS_DEFAULT_BOARD_B <- "B66125"  # Peel DSB

ATLAS_YEARS <- c(
  "2017-2018", "2018-2019", "2019-2020", "2020-2021",
  "2021-2022", "2022-2023", "2023-2024", "2024-2025"
)

ATLAS_YEAR_LABELS <- setNames(
  c(
    "2017-18", "2018-19", "2019-20", "2020-21",
    "2021-22", "2022-23", "2023-24", "2024-25"
  ),
  ATLAS_YEARS
)

# Exact palette derived from mockfigures.pptx / report.pdf
ATLAS_PALETTE <- list(
  ink          = "#203F3B",
  ink_strong   = "#21413C",
  ink_muted    = "#536A64",
  # UI theme accent (original report.pdf forest teal), kept separate from
  # School A / School B data encodings so blue always means School A.
  accent       = "#206B62",
  # School identity colours: blue/orange remain stable across comparisons.
  school_a     = "#0072B2", # Okabe-Ito blue: School A / Board A
  school_b     = "#E69F00", # Okabe-Ito orange: School B / Board B
  focus        = "#D55E00", # Okabe-Ito vermilion: high-contrast highlighted subgroup in Relationships
  canvas       = "#F4F6F1", # App background
  surface      = "#FFFFFF", # Cards & panels
  surface_tint = "#EDF3EE",
  surface_pill = "#E5ECE6",
  highlight    = "#E8F0EA", # Active year column / selected row tint
  border       = "#CFDAD2",
  hairline     = "#DCE5DF",
  missing      = "#A7AFB3",
  # Viridis-like sequential scale for Figure 1
  bins         = c("#FDE725", "#5EC962", "#21918C", "#440154"),
  # Map base colours
  map_ontario  = "#FAF8E9",
  map_neighbor = "#E0E7DC",
  map_water    = "#B9DCE2",
  map_shore    = "#A2C9D0"
)

# Redundant shape encoding for School A vs School B (never rely on colour alone)
ATLAS_SHAPES <- list(
  a_solid  = 16L, # Filled circle
  b_solid  = 18L, # Filled diamond
  a_hollow = 21L, # Hollow circle (for 2019-20 / 2020-21 carried-forward EQAO)
  b_hollow = 23L  # Hollow diamond
)

ATLAS_BIN_BREAKS <- c(-Inf, 0.05, 0.10, 0.20, Inf)
ATLAS_BIN_LABELS <- c("Below 5%", "5 to under 10%", "10 to under 20%", "20% or more")
ATLAS_MISSING_LABEL <- "No reported value"

ATLAS_MEASURE_LABELS <- c(
  pct_low_income      = "School-aged children in low-income households",
  pct_no_credential   = "Parents without a degree, diploma or certificate",
  pct_not_english     = "First language is not English",
  pct_not_french      = "First language is not French",
  pct_new_non_english = "New to Canada from non-English country",
  pct_special_ed      = "Students receiving special education services",
  pct_gifted          = "Students identified as gifted",
  pct_g3_reading      = "Grade 3 Reading",
  pct_g3_writing      = "Grade 3 Writing",
  pct_g3_math         = "Grade 3 Mathematics",
  pct_g6_reading      = "Grade 6 Reading",
  pct_g6_writing      = "Grade 6 Writing",
  pct_g6_math         = "Grade 6 Mathematics",
  enrolment           = "Enrolment"
)

ATLAS_MEASURE_SHORT_LABELS <- c(
  pct_low_income      = "Low-income households",
  pct_no_credential   = "Parents without a credential",
  pct_not_english     = "First language not English",
  pct_not_french      = "First language not French",
  pct_new_non_english = "New to Canada (non-English)",
  pct_special_ed      = "Special education services",
  pct_gifted          = "Identified as gifted"
)

#' Bin a 0-1 share vector into the 4 discrete ordered map classes
#'
#' @param x Numeric vector on 0-1 scale.
#' @return Ordered factor with 5 levels (4 bins + "No reported value").
bin_background_share <- function(x) {
  binned <- cut(
    x,
    breaks = ATLAS_BIN_BREAKS,
    labels = ATLAS_BIN_LABELS,
    right = FALSE,
    include.lowest = TRUE
  )
  out <- as.character(binned)
  out[is.na(x)] <- ATLAS_MISSING_LABEL
  factor(out, levels = c(ATLAS_BIN_LABELS, ATLAS_MISSING_LABEL), ordered = TRUE)
}

#' Shared bslib theme for Ontario School Atlas
atlas_bs_theme <- function() {
  bs_theme(
    version = 5L,
    bg = ATLAS_PALETTE$canvas,
    fg = ATLAS_PALETTE$ink,
    primary = ATLAS_PALETTE$accent,
    secondary = ATLAS_PALETTE$ink_muted,
    base_font = font_google("DM Sans", local = FALSE),
    heading_font = font_google("DM Sans", local = FALSE),
    border_radius = "10px"
  )
}

#' Shared ggplot2 theme for Figures 2A, 2B, 3A, and 3B
#'
#' @param base_size Base font size in pt.
theme_atlas <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(colour = ATLAS_PALETTE$ink),
      plot.title = element_text(
        face = "bold", size = base_size + 2, colour = ATLAS_PALETTE$ink_strong,
        margin = margin(b = 4)
      ),
      plot.subtitle = element_text(
        size = base_size - 1, colour = ATLAS_PALETTE$ink_muted,
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        size = base_size - 2.5, colour = ATLAS_PALETTE$ink_muted, hjust = 0,
        margin = margin(t = 8)
      ),
      panel.background = element_rect(fill = ATLAS_PALETTE$surface, colour = NA),
      plot.background = element_rect(fill = ATLAS_PALETTE$surface, colour = NA),
      panel.grid.major = element_line(colour = ATLAS_PALETTE$hairline, linewidth = 0.45),
      panel.grid.minor = element_blank(),
      axis.title = element_text(size = base_size - 1, colour = ATLAS_PALETTE$ink_muted),
      axis.text = element_text(size = base_size - 1.5, colour = ATLAS_PALETTE$ink_muted),
      strip.text = element_text(
        face = "bold", size = base_size - 0.5, colour = ATLAS_PALETTE$ink_strong, hjust = 0
      ),
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1, colour = ATLAS_PALETTE$ink)
    )
}
