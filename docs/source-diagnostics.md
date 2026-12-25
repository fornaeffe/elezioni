# Source download diagnostics on GitHub

## Purpose and scope

Use this before another hosting campaign when preparation stops on a source
download. It tests the full `workspaceSources()` inventory used by production,
not just the first failing source or the geography manifest. The current inventory
has **31 entries: 27 remote originals and four Git-tracked snapshots**. Local
verification found all 27 original files match their existing pins; this does not
establish connectivity from a GitHub runner.

The audit uses the same Node 24/Undici downloader, headers, retry policy and byte
checks as preparation. Two workers download remote sources independently of
downloaded caches and continue after every acquisition/checksum failure.
Git-tracked sources are verified directly at `repositoryPath`; their historical
URLs are not contacted. Every source gets a result, including aliases with
identical bytes. Successful responses are discarded after verification.

It writes only diagnostic evidence, with no production generation, model fitting,
application acceptance, release uploads or site publication. The existing mirror
configuration is read from `data/source-mirrors.json`; auditing never changes it.

## Launch the GitHub diagnostic run

Commit and push these diagnostic changes to the branch you want to test. No new
source release is needed. Use the existing **Hosting reassessment and Pages**
workflow, which is already registered on the repository's default branch.

Choose one `source_diagnostics` value:

| Value | What runs |
| --- | --- |
| `mirror` | Recommended first: the actual deployment routing, using the configured release (currently v3, ten files) and upstream URLs for the remaining remote sources. |
| `upstream` | Every remote source's official URL, including those already covered by v2. Useful to assess upstream connectivity separately. |
| `off` | Normal hosting reassessment, with its existing cold/warm acceptance. |

For `mirror` or `upstream`, only the source-diagnostics job runs. Set
`publish=false`; the reassessment/deployment jobs are skipped in diagnostic mode.
From the repository root, with the branch already pushed:

```powershell
$diagnosticBranch = git branch --show-current
gh workflow run hosting.yml --repo fornaeffe/elezioni --ref $diagnosticBranch -f source_diagnostics=mirror -f publish=false
```

Alternatively, open **Actions → Hosting reassessment and Pages → Run workflow**,
select that branch, choose `source_diagnostics=mirror`, leave `publish=false`, and
run. If the web form still reflects the older default-branch inputs, use the CLI
command with the pushed branch. GitHub documents branch selection and input flags
in [manual workflow runs](https://docs.github.com/en/actions/how-tos/manage-workflow-runs/manually-run-a-workflow).

Leave the full hosting/acceptance campaign user-launched. The diagnostic job has
a 60-minute limit to accommodate bounded retries across all sources; it usually
finishes much sooner when most sources are reachable.

## Read the result

A failed download makes the job fail **after checking all sources**. The workflow
summary lists every failed ID, actual acquisition kind, diagnostic code and time.
Download artifact **`source-audit-<origin>-<revision>-<attempt>`**, retained for 30
days. Start with `report.json`:

- `status`, `total`, `completed`, `passed`, `failed`, `elapsedMs` describe coverage.
- `revision`, `platform`, `node`, `hosted`, `runner`, `origin` identify the run.
- Each `results` entry has its source ID/path, official URL, actual acquisition
  location, expected/received byte counts and SHA-256, elapsed time and outcome.
- Failures preserve the diagnostic code and exception name, message, stack and
  cause chain. `audit.log` retains full stdout/stderr and downloader attempts.

The report is updated atomically after each source. A cancelled/timed-out run can
have `status=running` and `completed<total`: unchecked sources are unknown, not
successful. A passing run establishes reachability only from that runner at that
time; it does not guarantee future upstream availability.

For a downloaded artifact in `$auditDirectory`:

```powershell
$audit = Get-Content -LiteralPath (Join-Path $auditDirectory 'report.json') -Raw | ConvertFrom-Json
$audit | Select-Object status,total,completed,passed,failed,elapsedMs
$audit.results | Where-Object status -eq 'failed' | Select-Object id,acquisition,location,@{Name='code';Expression={$_.error.code}}
```

Connection timeouts identify transport failures; HTTP errors identify a server
response; `SOURCE_PIN_MISMATCH` identifies different bytes and requires review,
not a checksum bypass. Review all failures together before selecting any new
[mirror version](source-mirrors.md). Results for already mirrored files refer to
GitHub assets in `mirror` mode, not their official sites.

## Local command

From `web/`, for optional local comparison:

```powershell
npm run data:sources:audit -- --origin mirror
```

The default evidence directory is a new timestamped folder under
`data/derived/source-audit/`. `--origin upstream` selects official URLs;
`--output DIR` selects a directory relative to the working directory. Existing
`report.json` evidence is never overwritten. Local connectivity is not a
substitute for the GitHub diagnostic run.
