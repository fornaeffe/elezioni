# Result inspection with async derived reads

Reworked diagnostic navigation in the politics result table and reform single
simulation seat chart. A newer inspection revision now derives each view's
requested controls from its own editable state; async reads in Svelte boundaries
load the requested table pages and chart data. Removed effect-driven control
updates, imperative loads, and request lifecycle bookkeeping. The chart remains
lazy while its disclosure is closed, and edits in one view remain independent
until the next diagnostic navigation. Result-table controls and the chart view
are overridable derived values. A new inspection updates the requested
simulation, opens the chart and uses its requested chamber (Camera by default);
table pagination resets while its independently held table selection persists.
Internal edits persist until the next inspection.

Verification: Svelte MCP autofixer review and source diff review. No test suite
or acceptance campaign was run. Runtime behavior remains to be confirmed by the
user's focused browser verification. A follow-up cleanup removed local revision
tracking and separate local chart state in favor of overridable derived values.
