# Stable Parliament seats across grouping views

## Change

The chart previously recomputed rounded counts and layout from the displayed
groups. Coalitions appeared before standalone lists, independently of list
order; aggregating means before rounding could also transfer a dot between
unrelated subjects.

`parliamentGroupLayout` now positions and rounds the disjoint majority units in
list order, then maps each dot to its displayed group through unit IDs. Coalition
view preserves every position and constituent seat, even for noncontiguous
members. Standalone lists retain their seats; Rosatellum coalition uninominal
units retain their separate attribution in list view. The chart receives its
layout from the presentation helper and keeps existing selection and tooltip
behavior. Its caption explains the shared rounding and fixed positions.

Legend values remain unrounded means. Coalition dot counts are the sum of their
members' rounded counts, rather than a separate rounding of coalition means.

## Verification

- `npm test -- src/lib/politics/parliament.test.ts`: 5 tests passed, including
  per-dot ownership for Rosatellum residual units, reordered coalitions,
  noncontiguous membership, fractional means, ties, unknown/zero units and both
  chambers.
- `npm run check`: no errors or warnings. Svelte autofixer reported no issues or
  suggestions for either changed component.
- `npx playwright test --config playwright.development.config.ts reform-statistics.spec.ts -g "result sections distinguish pending requests" --reporter=list`:
  1 Chromium test passed. The added assertion compares every dot's coordinates,
  radius and owner through list-to-coalition-to-list switching. Existing checks
  also exercise selection, chamber switching and narrow-screen layout.

No long acceptance campaign or production election simulations were run; the
browser check uses the existing synthetic presentation fixture.
