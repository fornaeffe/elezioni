# Reform 2026 seat-source notice

The results show `R26_SEAT_SOURCE` once for the run. It identifies the
assignment decree or the provisional I08 estimate and its census date. A
single-chamber renewal names that chamber. The selected seat tables apply
throughout the run, so result presentation omits the repeated scrutiny
warnings. Scrutiny records the diagnostic and structured I08 provenance for
each chamber.

The stored-message queries suppress legacy repeats when the archived global
census notice precedes them in the event stream. Archives without that notice
retain their original warning in the UI. Raw archive events remain available.

The focused diagnostic, presentation, scrutiny, seat-table and compute suites
passed all 57 tests. `npm run check` passed with zero errors and warnings.
`npm run data:check` verified 19 production artifacts.
