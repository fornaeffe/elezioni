# Reform result messages

Use this guide for message presentation, frequency counting and saved-message
compatibility. For charts use the [results guide](politics-reform-2026-results.md);
for execution/recovery use the [application guide](politics-reform-2026-application.md).

## Reading order and controls

1. **Informazioni e avvisi generali** shows conditions applicable to every
   simulation once. Errors and warnings precede compact informational details.
   Codes and law references remain visible. The archive retains original wording. Execution
   failures are labelled separately, with saved/requested coverage when
   interrupted. A message without a simulation ID has no inferred global scope.
2. **Messaggi delle simulazioni** groups by severity and diagnostic code.
   The main count is distinct affected simulations / requested simulations,
   followed by its percentage. Occurrences count repeated events separately.
   Rows sort by error, warning, information, then affected frequency. Severity,
   chamber and text filters apply when submitted. Search includes the catalog copy, formatted details, and original evidence. Severity
   totals are ID unions across codes, rather than sums of overlapping rows.
3. Selecting a frequency opens **Simulazioni interessate**. Ascending unique
   IDs have pages of at most 50, an exact ID search and an original-reason text
   filter. Chamber filtering is inherited from the summary. Each ID can reveal
   its matching messages, formatted context and original wording, or select its result
   chart. The CSV button streams every filtered ID, including other pages.

All three lists and original-context pages are bounded to 50 entries. A message
appearing in every processed simulation remains a simulation message, rather
than becoming a global condition. For interruption the primary denominator
remains the original request; a secondary percentage reports saved simulations.
Unprocessed simulations are never considered message-free. Filters do not
reclassify severity, infer causality, merge reasons or rerun scrutiny. Original
reason fields distinguish contexts only when explicitly supplied by the source.

## Storage and archive contract

Results store `Diagnostic events v2`. Each row records the code, severity,
scope, simulation ID, original text, occurrences and available context such as
the chamber, legal reference, seat or draw ID. The optional JSON `Details`
cell carries validated, code-specific facts. Identical full-context events
within a run may share an occurrence count. The warning stream also keeps
original evidence and execution messages.

The [Italian catalog](../web/src/lib/results/diagnostic-copy.ts) supplies one
title and general description per known code and formats occurrence details
where available. Group descriptions depend on the code and stay stable under
filters. New structured diagnostic codes require a formatter in the catalog.
Unknown codes can still display their archived original text.

The application reads v2 event tables. Convert released v1 archives offline
with [migrate:politics](common-politics-scenario/files.md#upgrade-files-from-the-previous-public-release).
The converter preserves saved simulation membership and original text.
When the released record does not provide enough information for structured
details, the converted event keeps the original text. A historical aggregate
with only a first simulation ID cannot establish membership.

Queries read only durably published chunks, including raw execution messages
outside the manifest's short information preview. Summaries retain counters
per severity/code, never all distinct messages or simulation IDs. ID/context
queries scan the ledger with bounded pages; complete ID exports stream to OPFS.
There is no additional diagnostic cache or database migration. Queries validate
simulation ordering and coverage before presenting exact memberships. Ownership
checks and deletion waits cover message queries and exports. Concurrent exports
register their temporary files atomically for eventual session cleanup.

## Task-oriented code and checks

| Task | Entry points |
|---|---|
| Event representation, scope and distinct counting | `web/src/lib/core/diagnostic-messages.ts` |
| Italian titles, descriptions, formatting and text search | `web/src/lib/results/diagnostic-copy.ts` |
| Bounded archived queries and ID iteration | `web/src/lib/core/stored-diagnostics.ts` |
| Event creation and context preservation | `web/src/lib/politics/reform-2026/result-presentation.ts` |
| Message UI | `web/src/lib/results/GeneralMessages.svelte`, `SimulationMessages.svelte`, `AffectedSimulations.svelte` |
| Requests, exports, ownership, cleanup | `web/src/lib/workers/result-service.ts`, `core/result-store.ts`, `core/result-export.ts` |

Unit checks: `core/diagnostic-messages.test.ts`, `core/stored-diagnostics.test.ts`,
`reform-2026/result-presentation.test.ts`, `workers/reform-compute.test.ts`.
Browser check: `reform-messages.spec.ts` covers 1,201 affected IDs, overlapping
severities/codes, preserved contexts, interruption, global notes beyond the
preview limit, complete CSV and mobile layout.
`result-store.spec.ts` also checks concurrent export registration.
Run `npm run acceptance:reform` for production validation, types, full unit
coverage, project-base browser regressions and a root routing/worker smoke.
