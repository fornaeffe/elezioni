# Parliament hemicycle in politics results

Added the open-by-default **Parlamento** section immediately after **Vincitori
del premio** and before the existing mean elected/vote-share bars. Rosatellum
has no bonus-winner section, so its hemicycle precedes the mean bars.

- Independent **Raggruppamento** and **Ramo** controls select lists or
  coalitions/standalone lists and Camera or Senato.
- A reusable SVG chart owns its layout and legend. Pure TypeScript helpers
  prepare the groups and seat positions; no chart dependency or archive-format
  change is needed.
- Counts use the existing statistics overview and requested-run denominator.
  Incomplete outcomes retain confirmed lower bounds, marked **≥**; zero-seat
  groups remain in the legend. Foreign seats remain excluded.
- Rosatellum list statistics contain plurinominal seats only. The chart derives
  uninominal support counts by subtracting member-list confirmed seats from
  each subject's confirmed total, using the immutable executed scenario's
  memberships. Separate legend entries use the support's color. No coalition
  uninominal winner is invented as a member-list affiliate. Reform statistics
  already include final affiliations and require no subtraction.
- Each dot represents one elected seat. Largest-remainder rounding preserves
  the rounded total; the legend reports the original means to two decimal
  places. Ordering follows input order rather than an inferred political axis.
  This is an average composition, not the result of an individual simulation.

## Verification

- `npm run check`: zero errors and warnings.
- `npx vitest run src/lib/politics/parliament.test.ts src/lib/politics/execution/result-presentation.test.ts`:
  four tests passed. Coverage includes Rosatellum support/list totals, standalone
  support colors, missing requested runs, chamber selection, rounding, bounds
  and non-overlapping dot positions through a 392-seat chamber.
- `npx playwright test --config playwright.development.config.ts reform-statistics.spec.ts --grep "result sections distinguish" --workers 1 --reporter line`:
  one test passed, including default disclosure/order, grouping and chamber
  changes, and no horizontal overflow at 360 px. The initial browser attempt
  exposed an exact label-query mismatch in the test; role/name selectors fixed
  it. Desktop/mobile screenshots from the synthetic presentation fixture were
  inspected under `web/test-results/`. This test also built the static app;
  Vite reported large-chunk warnings.
- Svelte autofixer reported no issues in the new components or statistics
  integration. No acceptance or election-generation campaign was run.

Browser evidence uses synthetic reform results; Rosatellum's separate
uninominal accounting is covered by the focused TypeScript tests.

## Denser concentric rows

Following visual feedback, replaced the initial row-count heuristic with a
geometric balance between radial and tangential spacing in the same annulus.
For 392 seats this produces ten rows instead of five, with roughly twice the
dot diameter; 196 seats use seven rows instead of four. The calculation scales
with the represented total rather than branching on chamber. Counts, colors,
rounding and the chart footprint are unchanged.

The two focused parliament tests passed, including the existing bounds and
non-overlap checks. Direct layout inspection confirmed ten/seven rows and dot
diameters of 10.64/15.08 SVG units for 392/196 seats. `npm run check` passed with
zero errors and warnings. No further browser or acceptance campaign was run.
