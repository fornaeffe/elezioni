# Historical source membership tree

Replaced the historical source and option selectors with nested collapsible
sections. Election and selected poll sources are ordered by their observation
dates; solid and dashed accents distinguish elections from polls. Election
options retain the existing membership and M01 composition controls. Poll
options show their recorded memberships because the scenario contract does not
provide poll membership overrides.

Verification: Svelte autofixer reported no issues; `npm run check` passed with
zero errors and warnings. Poll memberships remain read-only in this editor.
