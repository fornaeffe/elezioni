# Inline diagnostic expansion and result navigation

## Behavior and ownership

- `SimulationMessages` uses a fixed table layout with explicit severity, simulation
  count and occurrence widths; the message column receives the remaining width.
  Description and affected-simulation controls independently expand sections in
  one full-width row immediately following their message. Only one message group
  is expanded at a time. Summary filtering and pagination close the expansion.
- `AffectedSimulations` retains ownership of its queries, filters and pagination.
  Its close action sits beside the heading and restores focus to the count
  control. CSV export is an accessible icon button beside the filter action.
  Simulation messages expand inside the corresponding list entry; changing ID
  pages closes them. Loading and error states remain local to the expanded entry.
- `PoliticsSessionResults` coordinates result navigation: inspection opens the
  result views and scrolls their containing area into view. A return action restores
  the originating button, including reopening containing disclosures. Its lifetime
  follows that button through attachment cleanup, so removing the source entry
  removes the return action. Result views retain independent editable controls.
- Styling stays with the rendering component and uses existing theme tokens.
  Expansion changes use event handlers, without state-mutating effects. Narrow
  screens retain horizontal table scrolling and wrapped controls/content.

## Verification

- `npm run check`: zero errors and warnings.
- Production build completed through the focused Playwright web-server setup.
  Vite reported chunk-size and plugin-timing warnings.
- `npx playwright test --config playwright.development.config.ts
  reform-messages.spec.ts --workers=1 --reporter=line`: both tests passed in the
  final run, using the freshly built application (`ACCEPTANCE_PREBUILT=1`).
  Coverage includes unchanged column widths on expansion, adjacent expansion
  placement, per-entry messages, navigation/return focus, close focus, filtering,
  full CSV membership, pagination, query failures/recovery and late replies.
  The existing 390px mobile screenshot/check also ran.
- The Svelte MCP analyzer reported no issues in the changed components. Its
  optional suggestion to replace the destination's `bind:this` was not adopted:
  the reference is used directly by the navigation event handler.
- Updated the failure-injection test for per-entry context lifetime and made its
  expansion-class assertion tolerate Svelte's generated scoped CSS class.
- No long acceptance campaigns were run. No legal or statistical logic changed.
