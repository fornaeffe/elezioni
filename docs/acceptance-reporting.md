# Acceptance output and selective inspection

Use this guide when running or reviewing acceptance. The
[common-politics acceptance guide](common-politics-scenario/acceptance.md) owns
the criteria and campaign commands. Reporting does not change those criteria.

Source download failures can be investigated independently with the
[source diagnostic report](source-diagnostics.md#read-the-result), before another
production/hosting campaign.

## Production gate

`npm run acceptance:reform`, from `web/`, writes under `ACCEPTANCE_OUTPUT`
(default `../data/derived/acceptance-release`):

| File | Purpose |
| --- | --- |
| `report.json` | Start here: policy/profile, overall status, input identities, stage exit codes/timings/log paths and validated selected-test counts/report paths. |
| `logs/*.log` | Complete combined stdout/stderr for each subprocess, including builds and preparation. |
| `unit.json`, `browser-*.json`, `editor-*.json`, `unified-*.json`, `root-smoke.json` | Full structured test results, including failures, skips and retries. |

The console prints stage start/completion, a heartbeat every minute, validated
counts and the final report path. A failed command prints only the final 3,500
log bytes; its complete output remains saved. A validation failure after exit
zero still fails the gate and points to the full test report. Failed stages
remain in `report.json` with their actual exit code or signal.

## National resource campaigns

`npm run benchmark:common-politics` (also `benchmark:politics`) writes under
`CP_RESOURCE_OUTPUT` (default `../data/derived/common-politics-resources`). Each
`MODEL-LAW-SIMULATIONS-WORKERS` filename stem has these files:

| Suffix | Purpose |
| --- | --- |
| `.summary.json` | Start here: outcome counts, legal acceptance and approved/unexpected failure counts, infrastructure/page-error counts, times, sampled memory, archive verification and evidence paths. |
| `.json` | Original full receipt: exact IDs/reasons, membership, identities and all memory/status samples. |
| `.log` | Full reporter stdout/stderr, including server output and complete test error messages. |
| `.playwright.json` | Structured test results and complete assertion failures. |
| `.archive.json.gz`, `.archive.json.gz.roundtrip.gz` | Original archive and verified import/re-export evidence. |

Console progress is one line per minute and on phase changes during preparation,
execution and archive verification, retaining real counters when the UI
provides them. Missing counters are not inferred. Archive verification has an
explicit start message; the final summary includes its outcome and timing.
Five-second memory sampling and thirty-second execution receipt saves are
unchanged. Summary counts never reclassify approved failed elections as complete.
Missing evidence is `null`, not zero. Full diagnostics and failed membership
remain in the original receipt. Pre-existing receipts need not have sidecars.

Failures show a bounded console excerpt and retain full details in the log and
Playwright JSON. A forced process termination may prevent final reports; inspect
the partial log and last durable receipt rather than assuming success.

## Vote-effect baseline (VE-05)

`npm run benchmark:vote-effect` prepares one reform/M02 campaign with 1,000 IDs,
four workers, joint Emilia-Romagna P01 and automatic h. Luca launches it manually.
See the [campaign guide](politics-vote-effect-campaign.md) for exact commands,
scope, timing and memory qualifications. It is separate from application gates;
it does not automatically run the four-pair final matrix or repeat legal failures.

Each invocation creates a distinct directory below
`data/derived/vote-effect-resources/`. Start with `campaign.summary.json`, then
read selected distributions/membership from `campaign.json`. `samples.jsonl`
retains process-memory/CPU/progress samples; `evidence.jsonl` retains every
exported ID and its full timing/diagnostics. Scenario, analysis, CSV, full logs,
Playwright report and a separate durable Chrome profile remain alongside them.
Missing measurements are null. A failed/interrupted run preserves its actual
status and exported membership; an incomplete export is not a claim that no
commits exist in the retained browser profile.
`benchmark:vote-effect:preflight` checks only the real scenario/assets/college
setup and marks its report `preflight: true`. Before computation, failures retain
the original RPC error/action and compact UI state in `setupDiagnostic`; they
are not reduced to a disabled-button timeout.

## Read only the evidence needed

From `web/`, select gate fields in PowerShell:

```powershell
$gate = Get-Content -Raw -LiteralPath '../data/derived/r26-21-acceptance/report.json' | ConvertFrom-Json
$gate | Select-Object status
$gate.checks | Select-Object name, status, passed, skipped, exitCode, elapsedMs, log, report
```

For a campaign, read its small `*.summary.json` first. Only if legal details are
needed, parse the linked full receipt and print selected fields:

```powershell
$summary = Get-Content -Raw -LiteralPath $summaryPath | ConvertFrom-Json
$summary
$receipt = Get-Content -Raw -LiteralPath $summary.receipt | ConvertFrom-Json
$receipt.legalAcceptance
$receipt.stored.legalErrors | Where-Object simulationId -eq 242
```

Use `Get-Content -Tail 40 -LiteralPath $logPath` for a first failure inspection,
then search the full log for the relevant stage/error. For browser JSON, inspect
failing test entries and their errors rather than printing its entire suite tree.
Keep IDs and diagnostics in their evidence files; include only the cases needed
to explain the finding in the conversation. During long runs, follow heartbeats
and phase changes instead of repeatedly polling empty output or unchanged files.
