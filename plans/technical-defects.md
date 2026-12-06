# Technical defects pass

## Plan

- [x] Reconcile the review against the latest `origin/main`.
- [x] Save the categorized technical and content gap report.
- [x] Replace rendered Unicode separators/symbols that appear as `<U+...>` in the browser.
- [x] Add click-based persistent school details to the Ontario relationship plot.
- [x] Verify and harden responsive map, table, modal, and relationship layouts at laptop sizes.
- [x] Run automated tests, smoke checks, and diff validation.
- [ ] Commit the technical-only changes locally without pushing.

## Scope boundary

This pass fixes behavior, rendering, and interaction defects. Plain-language copy, information hierarchy, and advanced control discoverability remain tracked in `docs/remaining-gaps.md` for the next iteration.

## Review

Implemented the technical pass in the map, compare, matcher, and relationship modules. Generated text now uses ASCII-safe separators and year labels; the Ontario relationship plot accepts clicks and exposes a persistent live detail region; responsive CSS and smoke-test coverage were updated. Automated tests pass (89/89), R parsing passes, `git diff --check` passes, and a `testServer` render check confirms no `<U+...>` placeholders in relationship context text. Browser automation was attempted but the Windows UI helper returned an access-denied cursor-position error, so final visual confirmation remains a manual smoke-test step.
