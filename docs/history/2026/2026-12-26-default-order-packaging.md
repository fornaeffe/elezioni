# Default ordering and packaging

Verified the reordered authored politics default. Source manifests and authored
dependency pins require no edits; `npm run data:workspaces:check` passes with the
existing snapshot descriptors. Historical acceptance receipts retain the hashes
of their original inputs.

The ignored local fitted-release package still contained the previous list and
coalition ordering. Regenerated its content-addressed assets and candidate pointer
from `web/` with:

```powershell
npm run data:reform:shares:release:prepare -- --output static/data/reform-2026/fast-share
```

Preparation and the embedded release verification passed, including source
integrity, matching semantic keys and complete legal allocation (588/588 seats).
The preparation took approximately 68 seconds. Its report is
`data/derived/fv05-acceptance/prepare-report.json`; full output is retained in
`data/derived/default-reorder-prepare.log`.

Updated the focused default tests to check each subject's color by identity,
filing membership independently of presentation order, and copy isolation by list
identity. The packaged scenario must still equal the authored projection exactly,
including ordering. All five tests pass with
`npm test -- scripts/workspaces/politics-default.test.ts`; output is retained in
`data/derived/default-reorder-tests.log`.

No full production pipeline, build or acceptance campaign was run.
