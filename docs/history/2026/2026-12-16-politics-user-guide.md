# Italian politics simulator guide

Added `/politics/guide`, a concise Italian introduction covering scenarios,
vote generation, scrutiny, basic controls, result interpretation and exports.
It links to the maintained GitHub documents on editor controls, M01/M02,
reform scrutiny and legal gaps, result semantics, session persistence and data
preparation. The shared politics editor links to it directly below its title,
opening a new tab with an explicit notice. Internal links use SvelteKit's
`resolve` to preserve the configured hosting base path. The page uses the shared
layout and owns only its reading-width and typography styles.

Verification: `npm run check` passed with zero errors and warnings; the Svelte
autofixer reported no issues or suggestions for either changed component.
All eight GitHub document targets exist in the checkout, and `git diff --check`
passed. No browser visual review or acceptance campaign was run; live GitHub
availability was not checked.
