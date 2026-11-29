# Ontario School Atlas — Style & Implementation Guide

Keep every view visually unified with `report.pdf` by reusing the shared helpers in `R/00_config.R`, `R/03_utils_format.R`, and `www/base.css`.

## 1. Colour Palette (`ATLAS_PALETTE` & CSS Variables)

| Token | R (`ATLAS_PALETTE$...`) | CSS (`var(--atlas-...)`) | Hex | Usage |
|---|---|---|---|---|
| Ink | `ink` | `--atlas-ink` | `#203F3B` | Body text |
| Ink Strong | `ink_strong` | `--atlas-ink-strong` | `#21413C` | Headings & active hover |
| Ink Muted | `ink_muted` | `--atlas-ink-muted` | `#536A64` | Subtitles, captions, table headers |
| School A (Teal) | `school_a` | `--atlas-school-a` | `#206B62` | School A, Board A, active buttons/tabs |
| School B (Rust) | `school_b` | `--atlas-school-b` | `#A94F2F` | School B, Board B |
| Canvas | `canvas` | `--atlas-canvas` | `#F4F6F1` | Page background |
| Surface | `surface` | `--atlas-surface` | `#FFFFFF` | Cards & chart panels |
| Surface Tint | `surface_tint` | `--atlas-surface-tint` | `#EDF3EE` | Subtle info panels |
| Surface Pill | `surface_pill` | `--atlas-surface-pill` | `#E5ECE6` | Ghost buttons & inactive pills |
| Highlight | `highlight` | `--atlas-highlight` | `#E8F0EA` | Active year column / hovered table row |
| Border / Hairline | `border` / `hairline` | `--atlas-border` / `--atlas-hairline` | `#CFDAD2` / `#DCE5DF` | Card borders & gridlines |
| Missing | `missing` | `--atlas-missing` | `#9FB1A8` | Schools with no reported value |
| Map Bins (4 classes) | `bins` | `--atlas-bin-1..4` | `#ACC5BA`, `#52877B`, `#286D64`, `#203F3B` | `<5%`, `5–10%`, `10–20%`, `≥20%` |

## 2. Redundant Encoding & `ggplot2` Conventions

- Always apply `+ theme_atlas()` (`R/00_config.R`) to every `ggplot2` / `ggiraph` plot.
- Never encode School A vs. School B by colour alone:
  - **School A**: `colour = ATLAS_PALETTE$school_a`, `shape = ATLAS_SHAPES$a_solid` (`16`, filled circle).
  - **School B**: `colour = ATLAS_PALETTE$school_b`, `shape = ATLAS_SHAPES$b_solid` (`18`, filled diamond).
- When values are equal in dot-pair charts, nudge School B slightly vertically so both markers remain visible.
- In Figure 2B (`mod_compare_trends.R`): keep the y-axis fixed at `0–100%`, and draw rows where `is_eqao_carried_forward == TRUE` (`2019–20`, `2020–21`) with hollow markers (`ATLAS_SHAPES$a_hollow = 21`, `ATLAS_SHAPES$b_hollow = 23`) and dashed segments labelled `"no new test"`.

## 3. Shared CSS Classes (`www/base.css`)

- `.atlas-view`: centered page container (`max-width: 1240px`).
- `.atlas-kicker`, `.atlas-title`, `.atlas-subtitle`, `.atlas-footnote`: uniform typography hierarchy on every screen.
- `.atlas-card`: white rounded card (`10px` radius, hairline border, soft shadow).
- `.atlas-panel`: soft sage-tinted inset container.
- `.atlas-school-card.atlas-school-a` / `.atlas-school-b`: 5 px teal/rust left-bordered header cards.
- `.atlas-btn-primary`, `.atlas-btn-ghost`: filled teal CTA button vs. muted pill back/change button.
- `.atlas-pill-tab` / `.atlas-toggle-pill` (+ `.is-active` / `.is-selected`): view tabs and Factor Toggle pills.

## 4. Formatting & Data Integrity Rules

- Use `fmt_pct()`, `fmt_pp_diff()`, `fmt_enrolment()`, and `fmt_year_short()` from `R/03_utils_format.R` everywhere.
- Never replace `NA` with `0` or impute missing values; show `"No data"` (or `"Suppressed (SP)"` for `enrolment_status == "suppressed"`).
- Always treat `school_number` and `board_number` as character strings to preserve leading zeroes.
