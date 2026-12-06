# Map performance pass

## Plan

- [x] Measure server-side map filtering, point preparation, and search-label generation.
- [x] Reduce browser rendering cost for the 4,941-school province view.
- [x] Prevent rapid timeline dragging from issuing one full map redraw per intermediate value.
- [x] Verify map behavior and run the full test suite.
- [ ] Commit the optimization locally and report whether it is ready to push.

## Findings

The measured R helpers are fast on the current data: filtering is below 0.02 seconds, point preparation is about 0.03-0.05 seconds, and search-label generation is about 0.01-0.03 seconds for 4,941 mapped schools. The likely bottleneck is browser-side rendering and Leaflet marker-cluster work when all markers are rebuilt, especially during rapid timeline changes.

## Review

Implemented `preferCanvas` for school circles, disabled cluster animation, enabled outside-viewport marker removal, cached the reactive search-choice labels, and debounced timeline year propagation by 150 ms. The full suite passes (90/90), R parsing passes, and a Shiny map server test can initialize and process a year change successfully. Browser frame-rate measurement was unavailable because the Windows UI helper could not initialize.
