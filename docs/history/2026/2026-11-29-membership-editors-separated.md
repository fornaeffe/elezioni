# Separate membership editors

Split the combined membership editor into
[`FutureListsMembershipsEditor`](../../../web/src/lib/politics/editor/FutureListsMembershipsEditor.svelte)
for future list memberships and
[`HistoricalSourceMembershipsEditor`](../../../web/src/lib/politics/editor/HistoricalSourceMembershipsEditor.svelte)
for historical source options and their M01 compositions. Advanced settings
now presents the editors in separate collapsible sections, with no view
selector. The “Altre liste” detail continues to show only its future list
memberships editor.

The separation gives each editor its own purpose and state while preserving the
existing membership editing behavior. The related
[TODO item](../../../TODO.md) is complete; its remaining editor tasks now link
to the appropriate component.

## Verification

- Svelte MCP autofixer reported no issues for the two new components and
  `AdvancedEditor.svelte`. It reported no issues in `SubjectsEditor.svelte` and
  retained three general suggestions about existing `bind:this` uses, outside
  this task's changes.
- Updated the two affected selectors in
  `web/tests/e2e/common-politics-editor.spec.ts`: the chamber-membership case
  opens the future-list section, and the source-membership case opens the
  historical-source section without the removed view selector.
- Both focused Chromium cases passed with
  `npx playwright test --config playwright.development.config.ts tests/e2e/common-politics-editor.spec.ts -g "new lists initialize every law|advanced controls edit source membership"`.
- No broader test suite or acceptance campaign was run.
