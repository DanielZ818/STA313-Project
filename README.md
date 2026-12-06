# Ontario School Atlas

The **Ontario School Atlas** is an R Shiny project for parents and guardians exploring Ontario schools in the context of their communities. Its map, school comparison, and relationship views connect reported background measures with school outcomes. The implementation follows `report.pdf` (Group: **Six Missing Values**, STA313); some views are still under development.

## Tech Stack And Why Chosen

- **R Shiny and bslib:** shared reactive state connects the views in one app.
- **Leaflet:** clustered school markers support province and neighbourhood exploration.
- **reactable:** sortable, searchable tables support choosing comparison schools.
- **Precomputed RDS tables and testthat:** keep startup data preparation separate and check shared data contracts.

## Team Ownership

| Member | Owns | Files |
|---|---|---|
| **Daniel** | Framework, data pipeline, integration, deployment | `app.R`, `data-raw/`, `data/`, `R/00`–`03`, `www/base.css`, `tests/`, `scripts/` |
| **Tanmay** | Figure 1 (Province & Neighbourhood Map + Year Timeline) | `R/mod_map.R`, `www/map.css`, `www/leaflet_clusters.js`, `dev/run_mod_map.R` |
| **Layla** | Figures 2A & 2B (Compare Two Schools + Expanded Trends) | `R/mod_compare_trends.R`, `www/compare_trends.css`, `dev/run_mod_compare_trends.R` |
| **Joonha** | Figure 2C (Similar School Matcher) | `R/mod_matcher.R`, `www/matcher.css`, `dev/run_mod_matcher.R` |
| **Charlie** | Figures 3A & 3B (Explore Relationships & Compare Boards) | `R/mod_relationships.R`, `www/relationships.css`, `dev/run_mod_relationships.R` |

## Quickstart (RStudio R Console)

1. Double-click `ontario-school-atlas.Rproj` to open the project in RStudio.
2. In the **RStudio Console** (bottom-left pane), confirm your working directory is the cloned repo root:
   ```r
   getwd()
   # If you opened RStudio without the .Rproj file, run:
   # setwd("path/to/STA313-Project")
   ```
3. Install required CRAN packages once:
   ```r
   source("scripts/install_packages.R")
   ```
4. Launch the full app from the **RStudio Console**:
   ```r
   shiny::runApp()
   # Or pin a specific port and force opening in your system browser:
   # shiny::runApp(port = 3838, launch.browser = TRUE)
   ```
   - Shiny will print `Listening on http://127.0.0.1:<port>` in the Console and open the app automatically.
   - If it opens in RStudio's built-in viewer, click **Open in Browser** at the top of that window (or paste the `http://127.0.0.1:<port>` URL into Chrome/Edge).
   - While running, the Console is busy; click the red **Stop** button (or press `Esc` in the Console) to stop the server.
5. Or run **only your own module** standalone from the RStudio Console while developing:
   - Tanmay: `shiny::runApp("dev/run_mod_map.R")`
   - Layla: `shiny::runApp("dev/run_mod_compare_trends.R")`
   - Joonha: `shiny::runApp("dev/run_mod_matcher.R")`
   - Charlie: `shiny::runApp("dev/run_mod_relationships.R")`

## Shared State Contract (`app_state`)

Every module has signature `mod_<name>_server(id, app_state, atlas_data)` and communicates exclusively via `app_state` (`R/02_state.R`):

- `app_state$active_view`: `"map"` | `"compare"` | `"match"` | `"relationships"` (use `navigate_to()` / `navigate_back()`).
- `app_state$year`: character year, e.g. `"2024-2025"` (`ATLAS_YEARS`).
- `app_state$school_a_id`, `app_state$school_b_id`: 6-character zero-padded `school_number` strings (e.g. `"004499"`).
- `app_state$change_target`: `"A"` or `"B"` (tells Figure 2C which school to replace).
- `app_state$map_filters`: persistent Figure 1 filter list (`board`, `school_type`, `school_level`, `colour_by`).
- `app_state$rel_context`: Figure 3 filter context (`tab`, `bg_measure`, `ach_measure`, `grade`, `subject`, `scope`, `board_a`, `board_b`).

## Git Workflow (`https://github.com/DanielZ818/STA313-Project`)

1. Pull latest `main`.
2. Create a feature branch for your view: e.g. `git checkout -b feat/map`, `feat/compare-trends`, `feat/matcher`, `feat/relationships`.
3. Only edit your own `R/mod_*.R`, `www/*.css`, and `dev/run_mod_*.R` files—never touch `R/00`–`03` or `www/base.css` without coordinating with Daniel so PRs never conflict.
4. Run `testthat::test_dir("tests/testthat")` before opening a PR into `main`.

## Deployment (Posit Connect Cloud)

- `.rscignore` excludes `report.pdf`, `cleaned_data/`, `data-raw/`, `dev/`, `tests/`, and `scripts/` so only `app.R`, `R/`, `data/*.rds`, and `www/` ship.
- Whenever a new `library()` dependency is added, Daniel updates `app.R` and regenerates `manifest.json`:
  ```r
  rsconnect::writeManifest(
    appDir = ".",
    appFiles = c("app.R", list.files("R", full.names = TRUE),
                 list.files("data", full.names = TRUE),
                 list.files("www", full.names = TRUE))
  )
  ```
