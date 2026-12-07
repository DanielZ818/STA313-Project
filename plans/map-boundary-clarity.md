# Map Boundary Clarity

## Plan

- [x] Add a failing test for the map boundary contrast and pan-time tile settings.
- [x] Reduce the Ontario fill opacity, strengthen its outline, and keep reference tiles loaded during pans.
- [x] Update the map smoke test and run the full test suite.
- [x] Commit locally on `main` without pushing.

## Review

Ontario's fill opacity is reduced to 0.65 and its outline is slightly darker and heavier. Both gray-canvas and reference tile layers now update while panning and retain four tile rows in their cache. The full R test suite passes. In a local browser check, the underlying map boundaries were more visible within Ontario and a pan loaded newly exposed map areas without waiting for the drag to end.
