# Ontario School Atlas: remaining gaps

This document records the review of the final app against the project report, mock-up feedback, and final-product rubric. It separates technical defects from communication, accessibility, and content refinements so they can be handled in separate iterations.

## Current status

The latest `main` includes the comparison tabs, comparison tables, history strip, and trends modal. The earlier comparison stub finding is closed.

Automated test status at the review point: 89 tests passing.

The communication redesign pass now addresses the major open items: semantic colour roles are separated, the map legend distinguishes cluster medians from individual values, the Relationships radar is replaced by an aligned dot plot, the app uses Find -> Compare -> Explore guidance, and key statistical terms and benchmark meanings are explained inline. Remaining work is visual smoke testing at the target viewport sizes and any refinements found during review.

## Technical defects

### 1. Unicode text can render as literal `<U+...>` strings

**Issue:** The Relationships view and some map text can display values such as `<U+00B7>` or `<U+2013>` instead of separators and dashes.

**Expected:** The browser should show readable text such as `2024-2025 | Grade 3 Reading` and should never expose encoding placeholders.

**Fix:** Use ASCII separators in server-generated text or encode symbols as HTML where the output is HTML. Save source files as UTF-8 and verify the browser DOM and screenshot after rebuilding.

**Rubric risk:** This affects “The final product is visually polished and well-organized” and “The final product is clear and effective in communication allowing viewers to navigate all parts of the product with ease; that is, it is self-contained and self-explanatory.”

### 2. Relationship scatterplot school identification relies mainly on hover

**Issue:** The Ontario relationship plot uses hover to identify an individual school. Hover is unreliable on touch devices and does not provide a persistent keyboard-friendly selection state.

**Expected:** A user can click a point and see a persistent school detail, while hover remains a convenience.

**Fix:** Add plot click input handling, select the nearest school, and render a persistent detail panel with school name, board, background percentage, and achievement percentage. Add an accessible table or equivalent fallback where practical.

**Rubric risk:** This affects “Each interaction meaningfully supports reader-driven analytical tasks,” “Every interaction is well thought-out and integrated into the design that supports a consistent and cohesive experience,” and the self-explanatory communication criterion.

### 3. Laptop-size layout needs final hardening

**Issue:** The map footer, floating cards, dense comparison tables, and trend modal can become cramped or clipped at 1050x720 and 1200x768.

**Expected:** Controls, footnotes, tables, and modal content remain readable and reachable at the documented laptop sizes.

**Fix:** Run the smoke tests at 1050x720, 1200x768, and 1440x900. Adjust bounded scrolling, minimum widths, modal body overflow, and bottom-card offsets where a defect is reproduced.

**Rubric risk:** This affects “Every view of the final product is visually polished and well-organized” and “The final product is clear and effective in communication.”

### 4. Browser verification is narrower than the automated test suite

**Issue:** Unit and server tests validate data contracts and calculations but cannot prove that browser controls, plots, focus states, and responsive layouts are usable.

**Expected:** The final app is checked through the actual map, matcher, comparison, trend, and relationship workflows.

**Fix:** Complete `docs/smoke-tests.md` and record any reproduced defects and fixes in the implementation plan.

**Rubric risk:** This protects the execution rows rather than representing a separate rubric item.

### 5. Relationship view styling is less consistent than the other views

**Issue:** Relationships uses a separate section and button treatment, which can make it feel like a different application.

**Expected:** Shared navigation, titles, cards, buttons, and focus states should communicate one product.

**Fix:** Reuse shared Atlas classes for behaviorally visible controls and keep view-specific CSS narrowly scoped.

**Rubric risk:** This affects “Every view of the final product is consistent and cohesive in visual design and semantic choices” and “The final product is visually polished and well-organized.”

## Communication, accessibility, and content refinements

This communication pass addressed the major items below. The descriptions remain as rationale and acceptance criteria for the implemented changes.

### 1. The Relationships view presents too many concepts at once

**Issue:** Users encounter Explore Ontario, Compare boards, Gaps over time, ranges, second indicators, medians, radar charts, and time comparisons in one workflow.

**Why it matters:** A parent may not know where to start or which control answers their question. Extra analysis only helps when its purpose is obvious.

**Implemented change:** Lead with one plain-language question and keep advanced options secondary. Explain how each advanced view answers a parent-relevant question.

**Rubric wording at risk:** “The visualization design provides rich analytical capabilities using various interactions to allow exploring and answering multiple analytical questions” and “The final product clearly addresses the needs of the target audience and accomplishes its communication and analytical goals.”

### 2. Some labels are too technical for the target audience

**Issue:** Terms such as median, cutoff, cohort, highlighted group, and board effect may be unfamiliar to parents.

**Why it matters:** Users can misread a median as an average, interpret a cutoff as a ranking threshold, or treat an association as proof of causation.

**Implemented change:** Add short definitions beside the relevant result, including what a median means, how a highlighted range is formed, and why a trend line does not prove cause and effect.

**Rubric wording at risk:** “The final product is clear and effective in communication…” and “The final product clearly addresses the needs of the target audience…”

### 3. Important controls are hidden behind expandable sections

**Issue:** Users may not realize that year, assessment, scope, or a second condition can be changed.

**Why it matters:** Hidden functionality can make an analytically rich app appear less capable.

**Implemented change:** Keep advanced controls collapsed when appropriate, but add a visible sentence describing what each section contains.

**Rubric wording at risk:** “Each interaction meaningfully supports reader-driven analytical tasks” and “The final product is clear and effective in communication… self-contained and self-explanatory.”

### 4. Screens need stronger next-step instructions

**Issue:** Some views show controls and plots without clearly stating what the user should do next.

**Why it matters:** A parent may not know whether to search, click, drag, compare, or open another view.

**Implemented change:** Add one action-oriented instruction to each view: search or zoom on the map, choose a comparison tab, drag a relationship range, or select a matcher row.

**Rubric wording at risk:** “The interactive visualization design as a whole is very clear and effective in communication…” and the self-contained/self-explanatory execution criterion.

### 5. Advanced Relationships features need explicit purpose

**Issue:** Aligned board-indicator and time-comparison features go beyond the mock-up and may look like unnecessary additions if their purpose is not clear.

**Why it matters:** The rubric rewards interactions that support analytical tasks, not interaction count by itself.

**Implemented change:** Connect each feature to a specific question or make it visually secondary.

**Rubric wording at risk:** “Each interaction meaningfully supports reader-driven analytical tasks” and “The visualization utilizes creative and original visual elements that are appropriate for the domain and enhance overall effectiveness.”

### 6. Benchmark labels need interpretation cues

**Issue:** “School A board median” could be mistaken for a target or ranking.

**Why it matters:** It is contextual information, not a performance goal.

**Implemented change:** Rename it to “School A board median for context” and explain that it is the middle reported value among schools of the same level and year.

**Rubric wording at risk:** “The final product is clear and effective in communication…” and target-audience alignment.

### 7. README status is stale

**Issue:** The README still says that some views are under development even though the latest main implements the comparison and trends views.

**Why it matters:** Conflicting project documentation makes the submission look unfinished.

**Implemented change:** Update the README after the technical pass to describe the current completed flows.

**Rubric relationship:** This supports polished, self-contained delivery, although it is not a separate rubric row.
