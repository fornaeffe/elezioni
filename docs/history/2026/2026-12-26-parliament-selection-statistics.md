# Parliament selection statistics

The chart center now shows `media`, `mediana` and `maggioranza` whenever units
are selected, for the active chamber. Clearing the selection clears the center.
The mean sums unrounded catalogue unit means, including partial coalitions;
zero, missing means and confirmed minima remain distinct. Median seats describe
the per-simulation sum, rather than a sum of individual medians.

`PoliticsParliament` owns a single selected-result promise shared by the center
and majority composer. Switching chamber or grouping only changes presentation;
it does not repeat sample aggregation. Suggestions remain explicitly requested.
The generic chart accepts a centered SVG snippet, keeping politics statistics
and styling in `PoliticsParliamentSummary`. Its text does not intercept pointer
events, preserving the interior hover-clearing behavior. SVG titles give exact
outcome coverage and the majority threshold; the composer retains full details
and operational errors. Loading and failed calculations do not show stale values.
The politics guide documents the three labels and unavailable/minimum values.

Verification:

- `npm run check`: no errors or warnings.
- Svelte MCP autofixer: no issues or suggestions in the four changed components.
- `npx vitest run src/lib/politics/parliament.test.ts src/lib/politics/majority.test.ts`:
  12 tests passed, including unrounded selected means, duplicate IDs, zero and
  missing data.
- `npx playwright test --config playwright.majority.config.ts`: 8 tests passed,
  covering shared aggregation, both chambers, partial groups, clearing, missing
  data, errors, suggestions, hover/focus and session teardown. These use synthetic
  fixtures; no production simulation or long acceptance campaign was run.
- Browser screenshots are saved under `web/test-results/`; the central-statistics
  test captures desktop and 360 px mobile views for visual review.
