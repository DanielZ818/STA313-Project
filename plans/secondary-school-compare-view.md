# Secondary-School Compare View

## Plan

- [x] Restore the map's compare action for all selected school levels.
- [x] In Compare, retain background and enrolment comparisons while hiding achievement content for comparisons involving secondary schools.
- [x] Add regression checks and update the map/Compare smoke test.
- [x] Run the full test suite and commit locally without pushing.

## Review

Removed the previous unpushed elementary-only compare-button change. The map button remains available for every school. If either selected school is secondary, Compare shows background percentages and enrolment history only; achievement content, trends, relationships, and achievement measures in the year strip are hidden. The full test suite passes, and a live browser check confirmed secondary schools are automatically compared with another secondary school. Committed locally without pushing.
