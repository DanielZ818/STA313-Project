# Map laptop layout

Keep Figure 1's Explore controls and map key accessible on laptop screens.

- [x] Reproduce the overlap on PR head a17682c at 1200 x 768 and 1050 x 720.
- [x] Put both cards in one bounded sidebar, with a scrollable Explore card.
- [x] Document reusable manual verification and check README accuracy.
- [x] Verify laptop and desktop layouts, dropdowns, colour selection, and existing checks.
- [x] Commit locally without pushing.

## Review

Original reproduction: approximately 53 px overlap at 1200 x 768 and 101 px at 1050 x 720. The fix allocates space using the actual card heights instead of a fixed reserve for the legend.

Verified in the full app: a 16 px gap separates the cards at both laptop sizes; scrolling exposes the second colour toggle and selecting it updates the key. At 1440 x 900 the Explore card needs no scrolling. Board, type and level dropdowns open, and searching for Agincourt opens its detail card. Existing testthat suite: 29 checks pass. git diff --check passes.

README opening and stack rationale updated to satisfy the commit workflow's README check. No runtime dependencies or data changes.
