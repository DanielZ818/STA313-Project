# STA313 Final Product Rubric Audit — Pass 1

- **Project:** Ontario School Atlas (`Six Missing Values`)
- **Evaluated commit:** `5510bdb` (`main` baseline when branching `rubric/fix-1`)
- **Evaluator perspective:** STA313 TA grounded in course taxonomy (`L1`–`L9`: Munzner, Cairo, Wilke, Knaflic, Bach) and official Final Product Rubric (`Quality of design` out of 10 + `Execution of the design` out of 4; `Contribution report` out of 1 excluded from this audit)
- **Method:** Static forensic audit of `app.R`, `R/*.R`, `www/*.css`, `www/leaflet_clusters.js`, `docs/*.md`, and `tests/testthat/*.R` (live browser verification at `1050x720` and `1200x768` still required before final submission)

---

## Summary Verdict

- **Recommended TA Mark:** **`10.5 / 14`** *(realistic STA313 grader range: `10.5–12.0 / 14`)*
  - **Quality of design:** `8.0 / 10`
  - **Execution of the design:** `2.5 / 4`
  - **Spelling / grammar penalty:** `0%` (UI copy is clean, grammatical Canadian English throughout; cross-view variable-naming drift is addressed under Execution Row 1)

This is an analytically ambitious, conceptually strong Shiny application that clearly internalizes core STA313 principles (What–Why–How, derived peer-matching metrics, honest `NA`/suppression handling, binned CVD-safe Viridis map scale, Okabe-Ito + redundant shape encodings, and thoughtful longitudinal caveats for pandemic carried-forward scores and the 2022–23 Census break). What holds the mark back from `13–14 / 14` is **cross-view cohesion and execution drift**—concentrated in **Figure 3 (`R/mod_relationships.R`)**, which switches from `ggplot2 + theme_atlas()` to base-R `graphics::plot()`, introduces red–green CVD-unsafe colours on gaps/slopes, has a broken `Compare -> Explore` board handoff (`once = TRUE`), and uses an awkward click-then-hover tooltip mechanic.

---

## Scorecard (Excluding Contribution Report)

| Section | Rubric Criterion | Tier Awarded | Mark |
|---|---|---|---:|
| **Quality of design (10 pts)** | 1. Perceptually & semantically meaningful choice of encodings | Meets expectations | **1.5 / 2** |
| | 2. Rich analytical capabilities using various interactions | Exceeds expectations | **2.0 / 2** |
| | 3. Each and every interaction supports reader-driven analytical tasks | Meets expectations | **1.5 / 2** |
| | 4. Creative and original visual elements appropriate for the domain | Meets expectations | **1.5 / 2** |
| | 5. Clearly addresses needs of target audience & communication/analytical goals | Meets expectations | **1.5 / 2** |
| **Execution of the design (4 pts)** | 1. Consistent and cohesive in visual design and semantic choices | Below expectations | **0.5 / 1** |
| | 2. Visually polished and well-organized | Below expectations | **0.5 / 1** |
| | 3. Every interaction is well thought-out and integrated cohesively | Below expectations | **0.5 / 1** |
| | 4. Clear & effective communication; self-contained and self-explanatory | Meets expectations | **1.0 / 1** |
| **Total** | *(Contribution report skipped)* | | **10.5 / 14** |

---

## Part 1: Quality of Design (`8.0 / 10`)

### Row 1 — Encodings: `1.5 / 2` (Meets expectations)

- **Awarded tier wording (`1.5`):** *"The visualization design is the result of perceptually and semantically meaningful choice of encodings with a few unnecessary or unmotivated visual elements."*
- **Adjacent tier wording (`2.0`):** *"The visualization design is the result of perceptually and semantically meaningful choice of encodings."*

**Strengths (`L3`, `L4`, `L7`, `L8`):**
- **Map (`R/00_config.R:43-62`, `R/mod_map.R:105-110`, `www/leaflet_clusters.js:14-61`):** Uses a 4-bin Viridis-like sequential ramp (`#FDE725` -> `#440154`, monotonic luminance `L*`, CVD-safe) appropriate for skewed, 5%-rounded shares, keeping missing values strictly outside the sequential scale in neutral grey (`#A7AFB3`, `"No reported value"`). Cluster bubbles avoid area-proportional GTA occlusion by encoding counts as digits inside compact bubbles coloured by cluster median with luminance-adaptive text contrast (`atlasTextColour`).
- **Compare & Trends (`R/mod_compare_trends.R:851-973`, `R/mod_compare_trends.R:1280-1322`):** Uses aligned common-scale position on `0`-anchored axes, redundant CVD-safe identity for School A vs. School B (Okabe-Ito blue `#0072B2` + circle `16` vs. orange `#E69F00` + diamond `18`), vertical overlap nudging (`±0.11`) on ties, fixed `0–100%` EQAO axes, and hollow markers (`21`/`23`) + dashed segments for `2019–21` carried-forward pandemic scores.
- **Relationships (`R/mod_relationships.R:840-856`, `R/mod_relationships.R:1062-1114`):** Strong pre-attentive figure-ground separation (`L4-1`: muted grey `#87958D` context + saturated `#D55E00` focus + white-haloed trend lines) and a well-motivated aligned horizontal dot-pair chart replacing a radar chart for board background profiles.

**Deductions preventing `2.0`:**
1. **Red–green CVD trap & traffic-light semantics (`L4-2`):** `R/mod_relationships.R:1607-1618` (Gaps over time Panel 2) and `www/relationships.css:43-52` (`slope_badge()`) colour positive vs. negative gaps and slopes in **green (`#15803D`) vs. red (`#DC2626`)**, with **no redundant shape** on the Panel 2 points (`pch = 21` for both). Red–green is CVD-unsafe and injects "good/bad" value judgments onto descriptive slopes whose meaning flips depending on the background variable (e.g., *Low-income* vs. *Gifted*).
2. **Minor semantic/redundancy slips:** Clicked scatterplot dots in Figure 3 use `#FDE725` (`R/mod_relationships.R:877`), colliding with Map Bin 1 (`Below 5%`). Figure 3B's side-by-side scatterplots drop the redundant circle/diamond shape pair (`pch = 21` for both boards) used in the chart directly above them.

---

### Row 2 — Analytical Capabilities: `2.0 / 2` (Exceeds expectations)

- **Awarded tier wording (`2.0`):** *"The visualization design provides rich analytical capabilities using various interactions to allow exploring and answering multiple analytical questions."*

**Justification:**
The four views form a genuinely complementary analytical workflow rather than a patchwork of disconnected plots:
1. **Spatial context (`1. Find`):** Province-to-neighbourhood exploration across 8 years, 2 background measures, 3 structural filters, and server-side search (`R/mod_map.R:501-557`).
2. **Contextualized school comparison (`2. Compare`):** Background-before-achievement tables and dot-pairs with board medians, derived relative enrolment (`% change vs first reported year`), graceful secondary-school adaptation, and a clickable 8-year trend strip (`R/mod_compare_trends.R:128-203`).
3. **Controlled peer selection (`Matcher`):** Dynamic multi-factor community matching (`rank_similar_schools`) using derived absolute pp gaps within the same board, grade range, and year (`R/mod_matcher.R:52-119`).
4. **Systemic patterns & longitudinal decomposition (`3. Explore`):** Multi-board scope filtering, subgroup range slicing, side-by-side Board A/B comparisons with cross-board reference trend lines, and a 3-panel time-gap view pairing group medians, derived subtracted gaps, and reporting-school counts to expose composition shifts across the 2022–23 Census break (`R/mod_relationships.R:1514-1671`).

---

### Row 3 — Reader-Driven Analytical Tasks per Interaction: `1.5 / 2` (Meets expectations)

- **Awarded tier wording (`1.5`):** *"Most interactions support some reader-driven analytical tasks with one or two unnecessary or unmotivated interactions."*
- **Adjacent tier wording (`2.0`):** *"Each and every interaction supports reader-driven analytical tasks."*

**Justification:**
Most interactions directly support Munzner Search/Query tasks (`Lookup` via school search, `Explore`/`Browse` via map zoom/timeline, `Compare` via matcher toggles, clickable year strip, board-median toggles, and outer-cutoff sliders). However, two interactions fall short of *"Each and every"*:
1. **Default local-slice OLS trend (`Show highlighted trend = TRUE`) & decoupled Figure 3B `Horizontal axis` (`R/mod_relationships.R:299-301`, `350-353`, `1155-1156`):** Fitting an OLS line by default over a narrow `10–20%` window—when ~76% of low-income values are rounded in 5% steps (only 3 discrete x-values)—produces noisy restriction-of-range slopes (`L8`). Allowing Figure 3B's horizontal axis to change independently while points and OLS fits remain silently sliced by the top-slider variable is unmotivated for parents and easy to misread.
2. **Dead-end click-then-hover scatterplot inspection (`R/mod_relationships.R:924-958`):** Hovering unclicked dots gives zero feedback, clicking does not show a persistent school detail panel, and inspecting a school in Figure 3 provides no way to send it to `2. Compare`.

---

### Row 4 — Creative & Original Visual Elements: `1.5 / 2` (Meets expectations)

- **Awarded tier wording (`1.5`):** *"The visualization utilizes creative and original visual elements that are appropriate for the domain or enhance overall effectiveness of the visualization."*
- **Adjacent tier wording (`2.0`):** *"The visualization design utilizes creative and original visual elements that are appropriate for the domain and enhance overall effectiveness of the visualization in a sophisticated manner."*

**Justification:**
- **Well above `Needs improvement (1.0)`** (*"only conventional visual elements"*): Notable bespoke, domain-appropriate craft includes custom JS median-coloured, digit-sized cluster bubbles + zoom-based dot scaling (`www/leaflet_clusters.js:38-121`), the custom dot-track map timeline (`www/map.css:475-592`), the zero-lag JS coordmap year-highlight overlay on the clickable trend plot (`R/mod_compare_trends.R:320-403`), the peer-matching workflow, and the custom **inverted two-wing outer-cutoff slider** (`blue <= left | grey excluded middle | orange >= right`) paired with the 3-panel denominator-aware gap timeline (`R/mod_relationships.R:402-445`).
- **Why `1.5` instead of `2.0`:** Core statistical charts remain standard idioms (dot-pairs, static scatterplots, standard tables), and Figure 3's base-R plots look utilitarian rather than a sophisticated bespoke visual system (e.g., no linked brushing, no school-pinning from Compare onto the province scatter, and no inline micro-visualizations in tables).

---

### Row 5 — Target Audience & Communication/Analytical Goals: `1.5 / 2` (Meets expectations — high 1.5 / borderline 2.0)

- **Awarded tier wording (`1.5`):** *"The final product somewhat addresses the needs of the target audience and accomplishes some of its communication and analytical goals."*
- **Adjacent tier wording (`2.0`):** *"The final product clearly addresses the needs of the target audience and accomplishes its communication and analytical goals."*

**Strengths:**
The `1. Find -> 2. Compare -> 3. Explore` progression, "student backgrounds first, then test results" framing, secondary-school adaptation in Compare, and plain-language caveats (especially the `2022–23` Census explanation in `R/mod_relationships.R:1682-1690`) align strongly with Ontario parents and guardians.

**Gaps preventing `2.0`:**
1. **Overly technical Figure 3 headlines:** Leading Figure 3A/3B answer boxes with OLS slope comparisons (`"each +1 pp ... is associated with -0.78 pp ... steeper than overall by 0.23 pp per +1 pp"`, `R/mod_relationships.R:742-806`) reads like a statistics lab report rather than parent-facing guidance, and neither *median* nor *OLS* is explained inline in Figure 3.
2. **Academic report labels in parent UI:** Every screen shows internal figure IDs (`FIGURE 1 / FIND A SCHOOL`, `FIGURE 2A / COMPARE SCHOOLS`, `FIGURE 2B / TRENDS OVER TIME`, `FIGURE 2C / COMPARE SCHOOLS`, `FIGURE 3 / EXPLORE PATTERNS`).
3. **Silent elementary-only scope in `3. Explore`:** A parent viewing a secondary school on the Map who clicks `3. Explore` in the topbar sees only Grades 3 & 6 with no visible header cue explaining that Figure 3 covers elementary schools only.
4. **Missing `"Users-find-themselves"` anchor (`L6`):** The school a parent just investigated in `1. Find` / `2. Compare` disappears on Figure 3A's province scatterplot.

---

## Part 2: Execution of the Design (`2.5 / 4`)

### Row 1 — Consistency & Cohesion: `0.5 / 1` (Below expectations)

- **Awarded tier wording (`0.5`):** *"Most views are consistent in visual design with a few components that are visually or semantically inconsistent from the rest of the product."*
- **Target tier wording (`1.0`):** *"Every view of the final product is consistent and cohesive in visual design and semantic choices."*

**Specific evidence:**
1. **Different plotting systems:** `R/mod_compare_trends.R` uses `ggplot2 + theme_atlas()` (soft `#DCE5DF` gridlines, open frame, `#203F3B` ink), while `R/mod_relationships.R` switches to **base R `graphics::plot()`** (`bty = "l"` black L-axes, distinct typography/margins/ticks). Figure 3 visibly looks built by a different teammate.
2. **Semantic colour & CSS divergence:** Figure 3 introduces red/green (`#15803D`/`#DC2626`) absent from `ATLAS_PALETTE`, uses separate `.r3-box` / hardcoded `#24352C` & `#DAE4DD` styling (`www/relationships.css:7-56`), puts a vermilion `#D55E00` border on every `.r3-answer` even on tabs that do not use vermilion, and uses `h2` instead of `h1` for its page title (`R/mod_relationships.R:156`). Matcher widens `.atlas-view` to `1520px` (`www/matcher.css:8-10`) vs. `1240px` elsewhere.
3. **Inconsistent measure & suppression naming across views:** `pct_no_credential` appears under **five different labels** (`"Parents: no credential"`, `"Parents without a degree, diploma or certificate"`, `"Parents without a credential"`, `"Parents without credentials"`, `"Parents without formal qualifications"`), and suppressed enrolment displays as `"Enrolment not reported"` on the Map (`R/mod_map.R:287-292`) vs. `"Suppressed (SP)"` in Compare/Matcher (`R/03_utils_format.R:41-47`).

---

### Row 2 — Visual Polish & Organization: `0.5 / 1` (Below expectations — borderline `1.0`)

- **Awarded tier wording (`0.5`):** *"The final product contains a few unrefined elements or some components appear unorganized."*
- **Target tier wording (`1.0`):** *"Every view of the final product is visually polished and well-organized."*

**Specific evidence:**
1. **Raw ASCII arrows & close glyph in production buttons:** `"<- Back to map"`, `"<- Back to overview"`, `"<- Back to comparison"`, `"Next: Explore relationships ->"`, `"> 2024-25"` (`R/mod_compare_trends.R:243`), and literal `"X"` on the Map close button (`R/mod_map.R:626`) instead of icons or HTML entities (`&larr;`, `&rarr;`, `&times;`).
2. **Leaked academic figure numbers:** `FIGURE 1`, `FIGURE 2A`, `FIGURE 2B`, `FIGURE 2C`, `FIGURE 3` kickers across all screens.
3. **Duplicate Map footnotes:** When a school is selected, the detail card prints `¹ Board median across same-level schools in this year.` (`R/mod_map.R:650-654`) while the bottom-left map overlay simultaneously prints `Board median: same level and year.` (`R/mod_map.R:1091-1096`).
4. **Base-R margin fragility & raw Unicode literals:** `board_indicator_plot` relies on fixed margins `mar = c(4.0, 13.5, 2.2, 11.5)` and `xpd = NA` right-margin labels (`R/mod_relationships.R:1075-1113`) that risk clipping at `1050x720`, and `R/mod_relationships.R` retains raw UTF-8 `—`, `–`, `→` literals (`lines 636, 1186, 1411, 1677–1686`) despite the `<U+...>` warning in `docs/remaining-gaps.md:15-23`.

---

### Row 3 — Well Thought-Out & Integrated Interactions: `0.5 / 1` (Below expectations)

- **Awarded tier wording (`0.5`):** *"Most interactions are integrated into the design in a consistent and cohesive manner, but a few interactions are implemented using an inconsistent design compared to the rest of the product."*
- **Target tier wording (`1.0`):** *"Every interaction is well thought-out and integrated into the design that supports a consistent and cohesive experience."*

**Specific evidence:**
1. **Broken `Compare -> Explore` board handoff:** `R/mod_compare_trends.R:1391-1402` writes `app_state$rel_context$board_a <- rec_a$board_number`, but `R/mod_relationships.R:533-556` only reads `app_state$rel_context` inside `observeEvent(TRUE, ..., once = TRUE)`. After startup, `Board A` in Figure 3B stays stuck on the initial default instead of syncing with the school just compared.
2. **Inconsistent click-then-hover scatterplot inspection:** Unlike the Map (where clicking opens a persistent detail card), Relationships scatterplots (`R/mod_relationships.R:924-958`, `1323-1348`) require **both** clicking a point **and** keeping the pointer hovered over it to see the tooltip—hovering unclicked dots does nothing, moving the mouse away hides the clicked school's details, touch/keyboard inspection fails, and it contradicts `docs/smoke-tests.md:36-37`.
3. **Unchecked self-comparison in Matcher directory:** Replacing School A via the directory (`R/mod_matcher.R:346-358`) permits selecting the exact same school as School B with no guard or warning.

---

### Row 4 — Clear, Effective, Self-Contained Communication: `1.0 / 1` (Meets expectations)

- **Awarded tier wording (`1.0`):** *"The final product is clear and effective in communication allowing viewers to navigate all parts of the product with ease; that is, it is self-contained and self-explanator."*

**Justification:**
A first-time viewer opening the deployed link without any write-up can understand and navigate every part of the app:
- Sticky numbered navigation (`1. Find`, `2. Compare`, `3. Explore`) stays synced with `app_state$active_view` (`app.R:62-112`).
- Every view opens with concise `First: ... / Next: ...` guidance, clear `Back` buttons, and explicit next-step CTAs.
- The Map key dynamically switches between cluster-median and individual-dot explanations on zoom (`R/mod_map.R:411-417`), the Matcher documents its ranking formula inline (`R/mod_matcher.R:268-292`), and caveats (`no new test`, `source change`, non-causal wording, exact reporting denominators) sit directly beside the visuals they govern.

---

## Prioritized Fix Checklist for `rubric/fix-1` (Target: `13.0–13.5 / 14`)

1. **Unify Figure 3 visual grammar & eliminate red–green (`Quality R1`, `Exec R1`):**
   - [ ] Convert Figure 3 plots (`ontario_plot`, `board_indicator_plot`, `plot_a`, `plot_b`, `timeline`) from base-R `graphics::plot()` to `ggplot2 + theme_atlas()` (or harmonize styling completely using shared `ATLAS_PALETTE` tokens).
   - [ ] Replace green/red (`#15803D` / `#DC2626`) in `timeline` Panel 2 and `slope_badge()` with CVD-safe neutral/Okabe-Ito encodings (with redundant shape/sign indicators).
   - [ ] Replace clicked-school dot fill `#FDE725` with a distinct non-Map-Bin highlight style, and restore circle/diamond identity consistency on Figure 3B.
   - [ ] Standardize variable labels (`pct_no_credential`, `pct_low_income`, `pct_not_english`) and enrolment suppression labels (`Suppressed (SP)` vs. `No data`) across all 4 modules via `R/00_config.R`.
2. **Fix interaction bugs & cross-view state handoffs (`Quality R3`, `Exec R3`):**
   - [ ] Observe `app_state$rel_context$board_a` reactively in `R/mod_relationships.R` (not just `once = TRUE`) so `Compare -> Explore` updates Board A.
   - [ ] Fix Figure 3 scatterplot inspection: allow direct hover preview on any dot AND render a **persistent selected-school card** on click (matching the Map and `docs/smoke-tests.md`), optionally with a `"Compare this school"` action and a pin showing School A from View 2.
   - [ ] Guard against selecting `School A == School B` in `R/mod_matcher.R`'s source-school directory.
   - [ ] Default `Show highlighted trend` to `FALSE` (or warn on narrow 5%-stepped slices) and review/clarify or tighten the decoupled `Horizontal axis` control in Figure 3B.
3. **Polish parent-facing UI copy & micro-details (`Quality R5`, `Exec R2`):**
   - [ ] Replace academic `FIGURE 1 / 2A / 2B / 2C / 3` kickers with user-facing step kickers (`STEP 1 / FIND A SCHOOL`, etc.).
   - [ ] Replace ASCII `<-`, `->`, `X`, and raw UTF-8 punctuation in R strings with clean HTML entities/icons (`&larr;`, `&rarr;`, `&times;`, `&mdash;`).
   - [ ] Remove duplicate board-median footnote on the Map when a school card is open.
   - [ ] Add an explicit `"Elementary schools only (Grades 3 & 6)"` scope cue in `3. Explore`'s header, and lead Figure 3A/3B answer callouts with plain-language medians (keeping OLS slopes secondary with a brief inline explainer).
   - [ ] Unify `.atlas-view` max-width (`matcher.css`) and `.r3-box` / `h1.atlas-title` usage (`mod_relationships.R`, `relationships.css`).
4. **Live responsive browser verification (`Exec R2`, `Exec R4`):**
   - [ ] Run `testthat::test_dir("tests/testthat")` and execute `docs/smoke-tests.md` at `1050x720`, `1200x768`, and `1440x900`, verifying zero `<U+...>` placeholders and zero clipped labels.
