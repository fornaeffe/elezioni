# Parliament majority statistics and filters

Preserved Luca's uncommitted restructuring of Parliament's explanatory text,
chart caption and selected-majority heading. Renamed `PoliticsMajorityComposer`
to `PoliticsMajorityStats`: manual composition belongs to the chart and legend;
the details component displays statistics and manages suggestions.

Moved “Svuota selezione” into Parliament's existing `ResultFilters` content,
beside grouping and chamber. `PoliticsParliament` still owns the selected IDs;
the generic filter wrapper needs no new props or domain logic. The button stays
disabled for an empty selection. Suggestions still update the same selection.

The saved text changes made selectors in `majority-composer.spec.ts` and
`reform-statistics.spec.ts` stale: both now locate “Maggioranza selezionata”, and
the latter checks the selected list name without the removed “Selezione:” prefix.
The majority browser test also checks the clear button's placement and disabled
state before selection and after clearing. Updated the current implementation
plan's component map and UI contract; historical records retain original names.

Verification:

- `npm run check`: no errors or warnings.
- Svelte MCP autofixer: no issues or suggestions in the affected components.
- `npx playwright test --config playwright.majority.config.ts`: 8 passed.
- `npx playwright test --config playwright.development.config.ts reform-statistics.spec.ts --grep "result sections distinguish" --reporter=list`:
  1 passed, including the updated selector in the built application. The build
  completed with chunk-size and plugin-timing warnings.
- Only focused checks using synthetic fixtures ran; no long acceptance campaign
  or production simulation was launched. No commit was created.
