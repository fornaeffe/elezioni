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

## Hosted audit reviewed

Luca ran the diagnostic workflow at revision
`77ad34245e5351f6b4f44a9e16d46d7b511372c7`. The supplied evidence is retained in
`data/github-artifacts/source-audit-mirror-77ad34245e5351f6b4f44a9e16d46d7b511372c7-1/`.
Read `report.json` first, then the three failed-source entries and selected
`audit.log` lines. The run completed all 31 entries in 197.6 seconds: 28 passed
and three failed. Compared reported paths and expected size/hash pins against
the current production inventory: no missing/duplicate/unexpected paths or pin
differences. Seven mirror downloads, four repository sources and 17 upstream
downloads passed.

All three failures exhausted their connection attempts after about 98 seconds
with `UND_ERR_CONNECT_TIMEOUT`, before receiving any bytes:

| Source | Host | Pinned local bytes |
| --- | --- | ---: |
| `municipalities-2021` | `situas-servizi.istat.it` | 3410103 |
| `legal-population-2021` | `esploradati.istat.it` | 545204 |
| `submunicipal-geography-2021` | `www.istat.it` | 9389933 |

Reverified the three local files against their manifest size and SHA-256; all
matched. These are candidate additions to one new acquisition mirror version,
requiring 13,345,240 extra bytes. A proposed v3 preserving all seven v2 assets
would contain ten assets totaling 111,980,640 bytes. This evidence establishes
which acquisitions failed on this runner, not their underlying network cause
or future reachability of the 17 currently successful upstream sources.

The audit/review is complete. Further mirror changes remain deferred for Luca's
decision; no source or mirror configuration, release notes, or runtime code was
changed during this review. No new network campaign or acceptance was launched.
