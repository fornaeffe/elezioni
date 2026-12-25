# Extended acceptance: scope the single-simulation chart assertion

The saved extended gate failed in `reform-statistics.spec.ts` at the assertion
that no page-wide `figure` was visible before opening **Seggi della singola
simulazione**. The error context identifies the visible figure as the average
Camera hemicycle. The [Parlamento addition](2026-12-16-politics-parliament.md)
deliberately opens that separate section by default: this was a stale selector,
not evidence of an application regression.

Scoped the assertion to the named single-simulation region and figure. The test
now checks lazy mounting on opening, removal on closing, and continued visibility
of the independent Parlamento chart. Application code and acceptance criteria
are unchanged.

## Verification and limits

From `web/`, against the existing static `/elezioni` build:

```powershell
$env:BASE_PATH='/elezioni'
$env:ACCEPTANCE_PREBUILT='1'
npx playwright test --config playwright.config.ts reform-statistics.spec.ts --grep "refinements preserve" --workers 1 --reporter line --output ../data/derived/acceptance-refinements-fix
```

One test passed in 7.6 seconds, including the remaining error-feedback and mobile
layout assertions. `git diff --check` passed.

Original evidence remains under `data/derived/acceptance-extended/`: start with
`report.json`, then `logs/09-browser-suite-elezioni.log` and the linked browser
error context. That run passed 1,401 unit tests and 80 browser tests before the
failure; one import test was interrupted and ten tests did not run. The runner's
additional error message reports the maximum-failure stop. These outcomes do
not establish another independent application failure or a complete pass.

No full acceptance campaign was rerun. Luca should launch
`npm run acceptance:extended` from `web/` to verify the remaining gate.
