# Web workspaces

Use this guide for workspace routing, scenario defaults, runtime loading and
shared UI. Use [data preparation](../data/README.md) for acquiring/importing data
and the [unified M01/M02 guide](vote-generation-unified-workflow.md) for reform
generation, fitting and model semantics.

## Repository boundary

Keep the app and its Node toolchain in `web/`, even after R retirement. The root
also owns shared source data, legal/model documentation, frozen regression
evidence and independent research. Moving the app would require coordinated
changes to preparation paths, fixture URLs, research replay bindings and docs
without removing those separate responsibilities. Run npm in `web/`, or use
`npm --prefix web run <script>` from the root. Reconsider a move only as a
separate repository-layout change with its own path and base-URL verification.

## Task map

| Task | Entry point under `web/` |
| --- | --- |
| Shared types and generation/persistence dependency boundaries | [Core contracts](core-contracts.md) |
| Common politics pairs and resource bounds | `src/lib/politics/scenario/registry.ts`, `src/lib/politics/execution/resources.ts` |
| Dedicated vote-effect analysis from a scenario (VE-01–VE-04) | `src/routes/politics/vote-effect/+page.svelte`, `src/lib/politics/vote-effect/`; [runtime and page](politics-vote-effect-runtime.md), [implementation plan](tasks/politics-vote-effect.md), [single measured baseline](politics-vote-effect-campaign.md) |
| Election routing and regional workspace contract | `src/lib/workspaces/registry.ts` |
| Common-politics domain and execution | `src/lib/politics/scenario/index.ts`, `src/lib/politics/execution/index.ts`; [contract](common-politics-scenario/contract.md), [execution](common-politics-scenario/execution.md) |
| Common politics editor, lifecycle and durable sessions | `src/lib/politics/CommonPoliticsWorkspace.svelte`, `workspace-controller.ts`; [editor](common-politics-scenario/editor.md), [lifecycle](common-politics-scenario/lifecycle.md) |
| Route composition and law selection | `src/routes/politics/+page.svelte`, `src/routes/emilia-romagna/+page.svelte` |
| ER editor and draft persistence | `src/lib/workspaces/RegionalErWorkspace.svelte` |
| Law adapters and statistical preparation | `src/lib/politics/execution/prepare.ts`, `rosatellum.ts`, `reform.ts` |
| Shared navigation, controls, messages and tables | `src/lib/workspaces/WorkspaceShell.svelte`, `RunControls.svelte`, `WorkspaceMessages.svelte`, `ResultTable.svelte` |
| Regional worker lifecycle | `src/lib/workspaces/controller.svelte.ts` |
| Metadata routing and one-shot cross-route imports | `src/lib/workspaces/import-routing.ts`, `navigation.ts`, `handoff.ts` |
| Snapshot resolution and schema/checksum checks | `src/lib/workspaces/data.ts`, `snapshots.generated.ts` |
| Memory/stored result pages | `src/lib/workspaces/result-access.ts`; exports remain in `src/lib/core/result-export.ts` |
| Politics result sections and local view state | `src/lib/politics/PoliticsSessionResults.svelte`; [component boundaries](#politics-result-components) |
| Authored defaults, exact dependency packaging and descriptors | [CP-04 defaults guide](common-politics-scenario/defaults.md) |
| Standalone list tickets at the previous-law boundary | `src/lib/scenario/politics-tickets.ts` |

The installed workflows are previous-law politics, reform politics with M01/M02,
and Emilia-Romagna regional elections. Municipal simulation remains unavailable;
its type does not register a runnable workspace. Fresh politics startup selects reform/M02 from the authored scenario.
Registry validation also runs at the worker boundary.

## Politics result components

Paths below are under `web/src/lib/`.

| Task | Owner |
| --- | --- |
| Disclosure markup, summary appearance and open state | `results/ResultSection.svelte`; use its compact variant for message details |
| Section order and diagnostic navigation | `politics/PoliticsSessionResults.svelte`, `politics/result-inspection.ts` |
| General diagnostics, message summary and affected-simulation drill-down | `results/GeneralMessages.svelte`, `SimulationMessages.svelte`, `AffectedSimulations.svelte`; domain styles in `diagnostic-messages.css` |
| Shared overview, bonus winners and seat endowments | `politics/PoliticsResultStatistics.svelte` |
| Parliament selection and majority indicators | `politics/PoliticsParliament.svelte`, `PoliticsMajorityStats.svelte`; disjoint catalogue-to-chart groups in `parliament.ts`, generic interaction and styling in `results/ParliamentChart.svelte` |
| Progressive minimal-majority search and reinforcement families | `politics/majority-search.ts`, `stored-majorities.ts`; `PoliticsMajoritySuggestions.svelte`, `PoliticsMajorityFamily.svelte`, `PoliticsMajorityProposal.svelte`; [search contract](tasks/politics-majority-search.md) |
| Means, vote distributions and summary pagination | `politics/PoliticsMeanResults.svelte`, `PoliticsVoteBoxplots.svelte`, `PoliticsSummaryTable.svelte`; pure boxplot assembly in `result-boxplots.ts` |
| Lazy national charts and reform election probabilities | `politics/PoliticsSeriesSection.svelte`, `politics/reform-2026/ReformElectionProbabilitySection.svelte` |
| Territorial selectors and plot activation | `politics/reform-2026/ReformTerritorialSpinogram.svelte` |
| Fixed candidate catalogue, final-slot probabilities and archive compatibility | `politics/candidate-results.ts`, `candidate-result-adapters.ts`, `stored-candidate-results.ts`; view in `PoliticsCandidateResults.svelte` |
| Single-simulation seats and stored-table paging | `politics/reform-2026/ReformSingleSimulationSeats.svelte`, `politics/PoliticsResultTables.svelte` |

Keep controls, request guards and errors with their view. Only the statistics
overview is shared between statistical sections. Diagnostic inspection sends a
new request to both the seat chart and table browser; their subsequent edits
remain independent. Preserve the workspace's keyed session reset, eager boxplot
statistics, lazy national chart mounting and retained territorial selectors.

The candidate section follows the territorial section and appears only for a
nonempty active fixed-candidate catalogue from the executed scenario. New runs
save that catalogue before dispatch, and per-person overall/final-slot evidence
after each run. Current generation keeps manually supplied people in their
explicitly declared slots. The viewer also preserves additional generated
candidatures recorded by earlier app revisions.
Requested simulations remain the denominator; unknown outcomes produce bounds
or `n.d.`, never assumed losses. Aggregate in the result worker on first opening;
changing the selected person reuses the bounded worker-local cache.
Old reform ledgers support overall probabilities and declared slots when their
destination columns are present; additional generated filings are unavailable.
Old Rosatellum archives lack individual outcomes and may lack the crosswalk
needed to identify active uninominal pins. Do not fetch newer geography or rerun
an archive to fill missing evidence.

## Defaults and compatibility

[`data/politics-default-scenario.json`](../data/politics-default-scenario.json)
is the single installed politics default. It includes complete common declarations,
per-law filings, model settings, run preferences and exact dependencies. See the
[CP-04 defaults guide](common-politics-scenario/defaults.md) for editing,
regeneration and retained reference inputs. Do not edit generated defaults.

Both politics routes (`/politics` and `/politics/editor`) use one common editor,
draft/controller and durable execution service for Rosatellum/M01, Rosatellum/M02,
reform/M01 and reform/M02. Selection is saved per law. Preparation loads/reuses
automatically, running locks edits, and both seeds change only through ordinary
field edits or their individual visible buttons. See the
[lifecycle guide](common-politics-scenario/lifecycle.md) for resource estimates,
compact session bounds, cancellation, quota recovery and exact checkpoint reuse.

Politics files use the [strict common formats](common-politics-scenario/files.md).
Old politics files are rejected and former draft keys are ignored and untouched.
Browsing/importing results never replaces the draft; only explicit scenario
loading does. Reset requires confirmation and preserves results with their
executed identity. Changed drafts are marked stale. Regional formats, persistence
and one-shot navigation handoffs remain independent.

Superseded politics workspace/editor trees, M00 worker dispatch and the old
politics default compiler are retired. Old scenario/default and transport helpers
live only under `web/tests/fixtures/retired-*` for isolated regression evidence.
The regional worker uses `workspaces/regional-runner.ts`; common politics uses
the pull-driven execution service. See [CP-08 acceptance](common-politics-scenario/acceptance.md)
for the full matrix, national campaign commands and measured-evidence boundary.

Previous-law scrutiny exceptions retain their R behavior. Execution errors now
identify the failing simulation/chamber and real elapsed time. The pre-preparation-migration
default's 1,000-run benchmark exposed the Camera flipper dead end at simulation 584; this
is an open legal-review blocker in [the plan](../TODO.md), not an
accepted 1,000-run campaign or a corrected scrutiny rule.
Its frozen input remains a regression fixture; the revised dataset need not
reproduce that same failing seed/simulation.

## Regeneration and checks

Use the [complete Node preparation pipeline](data-preparation.md). From `web/`:

```powershell
npm run data:prepare -- --download
npm run acceptance:dev
```

The complete command invokes all snapshot/default/catalog compilers in dependency
order. `data:workspaces:generate` remains available for focused compiler changes.
Runtime descriptors record exact snapshot bytes, schema and
SHA-256. Missing, changed or incompatible production assets fail; there is no debug
fallback. `acceptance:reform` includes the complete `data:check` gate.

Routine pushes use development acceptance. Release acceptance keeps functional
checks at `/elezioni` and a root routing/worker smoke; the broader two-base matrix
is optional. Follow [CP-08 acceptance](common-politics-scenario/acceptance.md) for
profile selection and commands.
Direct loads, refreshes, navigation, workers and required data must work at both
bases. Development tests may clearly skip absent generated fixtures; release
acceptance requires all data and rejects skips. The R implementation and temporary
runtime bridges are retired; frozen JSON regressions remain test-only evidence.
Public deployment remains a separate migration step.
