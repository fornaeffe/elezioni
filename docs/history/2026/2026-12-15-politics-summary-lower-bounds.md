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
