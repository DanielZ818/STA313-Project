# Matcher and Relationships Completion

## Plan

- [x] Add meaningful matcher regression coverage for ranking, factor selection, row selection, and A/B replacement navigation.
- [x] Verify matcher checks and commit them locally.
- [x] Correct relationships scope, trend lines, counts, and school selection behavior.
- [x] Add relationships regression coverage for the corrected calculations and filters.
- [x] Run the full test suite and live smoke checks.
- [x] Commit the relationships implementation and tests locally without pushing.

## Review

Matcher commit: `19f192a`.

Relationships focused tests: 16 passing. Full suite: 65 passing, 0 failing.
The local app starts and serves HTTP 200 on the recovered checkout.
