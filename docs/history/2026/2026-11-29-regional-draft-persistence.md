# Regional draft persistence

The Emilia-Romagna workspace restores its draft on mount. Field bindings and
handlers for edits, imports, reset and result-scenario restoration save through
the same function. The draft remains in `$state` and derived calculations stay
pure. Storage failures show a warning and leave the draft editable. Writes
are scoped to the mounted workspace so an import that finishes after navigation
cannot overwrite the saved draft. The existing storage key and format still
apply. [Regional workspace](../../../web/src/lib/workspaces/RegionalErWorkspace.svelte)

`npm run check` passed with zero errors and warnings. Five focused Chromium
tests passed, covering reloads after edits, import and reset, recovery from a
failed storage write, cross-workspace scenario handoff, Altre liste, regional
execution and restoration of the scenario associated with a result.
[Regional browser tests](../../../web/tests/e2e/regional-er.spec.ts)
