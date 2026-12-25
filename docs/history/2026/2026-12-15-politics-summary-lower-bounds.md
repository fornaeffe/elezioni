# Politics summary elected averages and lower bounds

The politics summary table hides the redundant `Mean elected` column and labels
`Confirmed elected minimum / requested` as **Eletti medi**. Each elected-average
cell (total, ordinary, bonus, special single-member and TAA proportional) receives
a `≥` prefix when its row has fewer known election outcomes than requested
simulations. This includes failed, interrupted and partially resolved outcomes;
fully observed rows retain exact values. Counts and unavailable vote means do not
receive the prefix.

The explanatory paragraph describes the requested denominator and lower-bound
notation. Numeric summary/export contracts and scrutiny behavior are unchanged.
Completed items were removed from [TODO](../../../TODO.md).

Verification: `npm run check` passed with zero errors and warnings; the Svelte
autofixer reported no issues or suggestions; the focused
`result-series.test.ts` suite passed all five tests, including preservation of
requested denominators and confirmed lower bounds. No browser verification or
long acceptance campaign was run.

Follow-up browser verification: updated the stale summary assertion in
`web/tests/e2e/reform-statistics.spec.ts`. The 1,201-run synthetic archive has
1,200 known outcomes and confirmed seats for the partial outcome; it now checks
the exact headings, observation counts, available vote mean and all five
elected-average lower bounds instead of expecting the hidden `Mean elected`
column's unavailable value. The focused Chromium test passed (1 test, 17.0 s),
including its lazy charts, mobile layout and old-archive checks, using
`npx playwright test --config playwright.development.config.ts reform-statistics.spec.ts --grep "reform chart families render" --workers=1 --reporter=line --output=test-results/reform-statistics-summary-update`
from `web/`. The static build and `git diff --check` passed. No application
change or full acceptance rerun was needed.
