# Reactive application status

The root layout provides the [status registry](../../../web/src/lib/app-status.svelte.ts) through `createContext()`. Regional and politics workspaces and the politics editor register readers on mount. `$derived` and `$derived.by` read the operation state and diagnostics where they originate. Temporary transfers register for their duration, and component teardown removes all of its readers, including pending transfers.

The [status box](../../../web/src/lib/AppStatus.svelte) prioritizes errors, then work in progress, then ready entries. It uses registration order within each state. Dismissal applies to an individual failure, so unrelated updates keep it dismissed and a fresh occurrence can surface. Editor asset loading has its own status and remains retryable after unrelated edits. Regional progress and elapsed time come from the execution controller, with imported results supplying their saved timing.

`npm run check` passed with zero errors and warnings. Twelve focused Chromium tests covered status priority and dismissal, editor cancellation and retry, cleanup on client-side navigation, regional execution, and editor imports and geographic edits. All twelve politics workspace controller unit tests passed.
