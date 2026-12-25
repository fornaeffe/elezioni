# Complete source download diagnostics before another mirror release

Luca reported another hosted preparation failure: `submunicipal-geography-2021`
timed out connecting to `www.istat.it`, exhausting three attempts over 98.1
seconds. This is the same failure class as the preceding government/Gazzetta
downloads, on another endpoint; it does not establish a shared network cause.
The new runner's complete artifacts were not supplied in this task.

Inventoried the exact `workspaceSources()` production dependencies: 31 entries,
27 remote originals and four Git-tracked geography snapshots. Read and verified
all local copies against their original manifest sizes/SHA-256. The remote-entry
byte total is 328,208,227, including aliases with identical contents. Local
verification does not establish GitHub reachability. Luca selected diagnostics
first, with any further mirror changes deferred until the report is reviewed.

Added `npm run data:sources:audit`, using the production inventory and shared
downloader without consulting downloaded caches. Two workers continue across
transport and byte-verification failures; repository sources are verified directly
without contacting historical URLs. The report retains actual acquisition URLs,
expected/received sizes and hashes, timings, error codes, stacks and causes.
Serialized atomic updates preserve complete snapshots after each checked source;
existing evidence is not overwritten. Failures produce a nonzero exit only after
all sources are checked. Complete stdout/stderr is retained by the workflow.

The existing hosting workflow has a new manual `source_diagnostics` choice:
`mirror` tests actual deployment routing, `upstream` tests official URLs, and the
default `off` retains ordinary reassessment. Diagnostic mode runs only its
dedicated job, with a failure summary and 30-day artifacts; production preparation,
acceptance, browser installation and site publication are skipped. Reusing the
registered workflow permits branch-specific diagnostic dispatch via CLI. See the
[launch and report guide](../../source-diagnostics.md).

Verification: 47 focused tests passed across the new audit/helper CLI tests and
existing downloader/preparation tests. These cover continuation after failures,
cache bypass, repository sources, selected mirror URLs, two-download concurrency,
complete failed report persistence, exit status and GitHub summary output.
`npm run check:data` and `git diff --check` passed.

The source manifests, source-mirror configuration and existing release notes are
unchanged. No release, commit/push, hosted diagnostic run, full preparation or
acceptance campaign was launched. Luca must push this branch and dispatch
`hosting.yml` with `source_diagnostics=mirror` and `publish=false`, then review all
failed results before deciding which sources belong in a subsequent release.
