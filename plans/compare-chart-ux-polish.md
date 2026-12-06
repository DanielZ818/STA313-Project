# Compare Chart UX Polish

## Plan

- [x] Add a visible, course-clear key for School A, School B, and the board median in both Step 2 dot-pair charts.
- [x] Give each static chart a meaningful screen-reader description.
- [x] Reduce Step 2's above-chart vertical spacing at laptop-height viewports while preserving readable chart rows and school context.
- [x] Update the smoke checks and run the full test suite plus a local browser review.
- [ ] Commit the focused change and push `main`.

## Review

The marker key is visible on both Step 2 tabs. Compare charts now expose meaningful alternative text, as do the trend and Relationships charts; browser accessibility inspection confirmed descriptions instead of “Plot object”. At 1265 x 720, the selected chart and key are reachable with a short scroll while school names remain in context. The full test suite and R parsing passed. The requested 1050 x 720 and 1200 x 768 manual smoke checks remain for a follow-up pass.
