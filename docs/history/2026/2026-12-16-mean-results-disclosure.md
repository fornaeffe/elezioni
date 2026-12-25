# Mean results closed by default

Removed the explicit `open` prop from `PoliticsMeanResults`, using the shared
`ResultSection` closed default for both national election laws.

Browser tests now open the section before using its controls. An archive-loading
wait checks the visible section rather than its hidden chart. The selector test
checks that the section starts closed, the chart is hidden and opening it makes
the chart visible; lifecycle checks also assert the closed default.

Verification: `npm run check` passed with no errors or warnings; the Svelte
autofixer reported no issues. The focused Chromium test `reform selectors display
one chart per family and replace the selected data` passed (1 test).
Other browser tests and full acceptance campaigns were not run.
