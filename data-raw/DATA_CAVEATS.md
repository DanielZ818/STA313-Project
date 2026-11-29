# Data Caveats & Derived Schema Guide

This document explains the rules baked into `data/*.rds` (built from `cleaned_data/ont-school-demo-info-cleaned.csv` by `data-raw/build_derived_data.R`).

## 1. Scale and Formatting Rules
- **All `pct_*` columns are on a `0–1` numeric scale** (e.g., `0.15` = `15%`). Multiply by `100` for percentage labels and percentage-point (`pp`) differences, or use `fmt_pct()` / `fmt_pp_diff()` from `R/03_utils_format.R`.
- **Missing values (`NA`) are never imputed or coerced to `0`.** A `0` in the data is a reported `0` (subject to privacy rounding); an `NA` must render as `"No data"` or a grey/missing category so missingness is never misread as `0%`.
- **`school_number` and `board_number` are character IDs** with leading zeroes preserved (e.g., `"004499"` for Agincourt Junior Public School). Never convert them to numeric.

## 2. Enrolment Suppression
- `enrolment_status` is one of `"reported"`, `"suppressed"` (`SP` in source), or `"unavailable"` (`NA` in source).
- `enrolment` is numeric when `enrolment_status == "reported"` and `NA_real_` otherwise; `enrolment_raw` keeps the original string (`"SP"`, `"NA"`, etc.).
- Use `fmt_enrolment(enrolment, enrolment_status)` so suppressed records display `"Suppressed (SP)"` rather than `"NA"`.

## 3. Known Longitudinal & Scope Caveats
- **`is_eqao_carried_forward` (`2019-2020`, `2020-2021`)**: No new provincial EQAO assessments were conducted; for ~96% of schools these rows repeat `2018-2019` results. In Figure 2B (`mod_compare_trends.R`), render these points with hollow markers (`ATLAS_SHAPES$a_hollow`, `ATLAS_SHAPES$b_hollow`) and dashed connecting lines (`"no new test"`).
- **`is_low_income_break` (`2022-2023`)**: Low-income household indicator methodology changed (provincial median shifted from `15%` to `10%`). Flag this year when displaying longitudinal low-income trends.
- **`is_g9_math_provisional` (`2023-2024`, schools `"918997"` & `"834718"`)**: Source workbook contained `100` instead of a `0–1` fraction and was provisionally scaled to `1`.
- **Elementary vs. Secondary scope**: `atlas_data$schools` keeps all 39,072 rows (Elementary + Secondary) so Figure 1 (`mod_map.R`) preserves all `4,941` mapped schools in `2024-2025` and the School level filter. `atlas_data$elementary` provides the pre-filtered Elementary subset (`school_level == "Elementary"`) for Figures 2 and 3.
