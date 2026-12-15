# Result-section loading states

`PoliticsResultStatistics.svelte` now distinguishes pending bonus winners
(`null`) from a successfully loaded empty list. While pending it displays
“Caricamento dei vincitori del premio…” with `role="status"`; the existing
no-awards message appears only after a successful empty response.

Seat endowments and bonus winners load independently after the statistics
overview is ready. Each section owns its error and loading feedback, so an
endowment failure cannot prevent winners from loading. Existing unmount guards
remain in place. Empty endowments still hide their section after loading.

`PoliticsVoteBoxplots.svelte` now renders its disclosure while data are pending,
with loading feedback, a section-specific error or a genuine empty state.
Its requests remain eager and chart rendering remains tied to the disclosure.
The other result views inspected already distinguish loading from empty data:
probabilities, chart panels, single-simulation seats, table pages and diagnostics.

Verification:

- `npm run check`: zero errors and warnings.
- Svelte MCP autofixer: no issues or suggestions in either changed component.
- Static production build passed as part of the focused browser run.
- Two focused Chromium tests passed: controlled pending requests, an empty bonus
  response, independent endowment failure and boxplot completion; plus the
  existing result-refinements regression covering nonempty bonus probabilities,
  coalition data, local selections and feedback.

Browser command from `web/`:

```powershell
npx playwright test --config playwright.development.config.ts reform-statistics.spec.ts --grep "result sections distinguish|refinements preserve" --workers 1 --reporter line
```

The final focused run reused the freshly built application with
`ACCEPTANCE_PREBUILT=1`: 2/2 passed in 9 seconds. Complete output was retained at
`$env:TEMP\elezioni-result-loading-playwright.log`. These presentation tests use
synthetic saved results; no fitting or long acceptance campaigns were run.
