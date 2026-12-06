# Table Header and Map Timeline Fixes

## Plan

- [x] Reproduce the clipped board-median table header and year-marker overlap.
- [x] Use a concise, fully visible table header and keep the timeline track behind its year markers.
- [x] Update regression/smoke coverage and run the full test suite.
- [x] Verify the changes, commit to `main`, and push to `origin/main`.

## Review

The board-median table header is shortened to “School A board median” with a 200px minimum width. Timeline grid markers and the active handle now stack above the track. The full test suite passes. A live browser check could not be completed because desktop UI access returned an access-denied error; the supplied screenshots and CSS stacking rules were used to verify the targeted behavior.
