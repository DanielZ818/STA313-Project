# Smoke tests

## Map

- Action: Open the full app at 1200 x 768 and 1050 x 720. Use Find, scroll inside Explore schools, and select each colour measure.
  Expected: The Find step and next-action instruction are visible; both colour controls remain reachable, the key explains cluster medians in province view and individual values after zooming, and the timeline track stays behind each year marker.
- Action: Repeat at 1440 x 900, then search for a school and open each board, type, and level dropdown.
  Expected: The controls and dropdown choices remain usable, the key stays visible, and searching selects the school and opens its detail card.
- Action: Zoom into the map and pan across several municipalities, including a drag that exposes previously unseen tiles.
  Expected: Administrative boundary lines remain visible through Ontario's fill; newly exposed basemap tiles update during the drag without a large blurry or empty patch remaining after the pan ends.

## Matcher

- Action: From Compare, click Change on School A, search the source-school directory, inspect school/board/type/grade/enrolment/background columns, and select a school.
  Expected: The directory is alphabetized by school name by default and supports search, sorting, and paging; confirming replaces School A and returns to Compare while School B stays unchanged.
- Action: From Compare, choose Change for School B, toggle one or more background factors, select a ranked match, and click Compare selected school.
  Expected: The table updates its visible gap columns and eligible count; the selected school replaces School B and the app returns to Compare.
- Action: Repeat with Change for School A.
  Expected: The selected match replaces School A, while the reference School B remains unchanged.

## Compare and trends

- Action: Select a secondary school from the map, click “Compare with another school”, and inspect Overview and the available tabs.
  Expected: The button remains available; Compare shows student-background indicators and enrolment history, while achievement tables, tabs, trends, and achievement-only year-strip measures are omitted.
- Action: Open Compare, switch among Overview, Student background, and Achievement, then change the year and history-strip measure.
  Expected: The Compare step and next-action instruction are visible; tables, gap summaries, dot-pair charts, and the eight-year strip update; board-median table headers are fully visible; both dot-pair charts visibly define circle, diamond, and board-median tick marks; the selected year column is visibly highlighted and suppressed enrolment is shown as “Suppressed (SP)”.
- Action: At 1050 x 720 and 1200 x 768, open Student background and Achievement from the top of Compare; inspect each chart's accessibility text in the browser accessibility tree.
  Expected: The chart and marker key are easy to reach without losing the selected-school context, and each chart has a meaningful description instead of the generic “Plot object” label.
- Action: Open Explore trends, change grade and subject, and click each year marker including 2019–20 and 2020–21.
  Expected: The chart remains on a 0–100% axis, the selected-year readout updates, and carried-forward years use hollow markers with dashed connecting segments.

## Relationships

- Action: Open Explore, choose Explore Ontario, change Geographic scope between All Ontario and a board, and hover a scatterplot point.
  Expected: The Explore step and question-driven title are visible; the plot title updates its scope and school count, the overall trend line remains visible, and the hover text identifies the school and both percentages.
- Action: Click an Ontario scatterplot point, then move the pointer away from the plot.
  Expected: The selected school's name, board, background percentage, and achievement percentage remain visible in the detail panel.
- Action: Open Compare boards and inspect the aligned board-indicator dot plot, then hover points in each achievement panel.
  Expected: The board-indicator plot uses one shared 0-100% scale with blue/orange Board A/B markers and connectors; both achievement panels use the same axes, show their own OLS line and school count, and display the hovered school's name, background percentage, and assessment percentage.

## Rendering and responsive checks

- Action: Inspect map, compare, matcher, and relationship text at 1050 x 720 and 1200 x 768.
  Expected: No `<U+...>` placeholders appear; cards, tables, footnotes, buttons, and modal contents remain readable and reachable.
