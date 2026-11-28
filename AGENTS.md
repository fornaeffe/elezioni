# Agent Instructions

This repository contains a static SvelteKit and TypeScript simulator under
`web/` for Italian national and Emilia-Romagna regional elections. Municipal
simulation remains deferred. Production preparation uses Node/TypeScript;
the retired R implementation is available only in Git history.

Use [`TODO.md`](TODO.md) as the active task list. Record substantive completed
work, rationale, verification and limitations following the
[project history convention](docs/history/README.md). Keep this file limited to
stable instructions.

## Engineering Philosophy & Architectural Standards

### 1. Long-Term Maintainability Over Quick Fixes
- **No Band-Aid Solutions:** Never implement tactical workarounds, hardcoded edge-case `if/else` patches, or duplicate logic just to make a test pass or close a task quickly. Always trace issues to their root cause and design the cleanest, most idiomatic long-term solution.
- **Holistic Codebase Awareness:** Before writing any code, thoroughly explore related modules, existing abstractions, data schemas, and architectural patterns across the repository. Ensure every new change aligns with and strengthens the overall system design.
- **Zero Technical Debt Policy:** Prefer modular, extensible, and strongly-typed implementations over minimal diffs. If a feature exposes a flaw in how data flows or how components are coupled, fix the underlying abstraction rather than working around it.

### 2. Proactive Refactoring & Scope Expansion
- **Think Like a Staff Engineer:** Do not limit yourself strictly to the narrowest literal interpretation of the prompt if doing so degrades codebase quality. Evaluate how the requested change impacts the broader repository goals (performance, maintainability, modularity, and clarity).
- **Propose Broader Improvements:** Whenever you identify duplicated patterns, tight coupling, leaky abstractions, or structural bottlenecks adjacent to your task, proactively highlight them and propose a broader refactor.
  - *For small/medium improvements:* Apply the clean refactor directly as part of your solution and explain the architectural reasoning in your summary.
  - *For large-scale or breaking architectural shifts:* Outline the proposed refactor clearly — explaining the long-term benefits and trade-offs — and ask for confirmation before executing sweeping changes across unrelated modules.

### 3. Execution Workflow
- **Analyze First, Code Second:** Map out the affected components, edge cases, and architectural implications before modifying files.
- **Verify System-Wide Impact:** After making changes, check downstream consumers, shared utilities, and test suites to ensure consistency across the entire repository, updating documentation or types wherever contracts evolve - but do not run long testing batches by yourself, ask me to launch them (see below about testing).

## Working Principles

- Keep the project clean, clear, and scalable. Prefer a sound long-term design
  over a shortcut that creates recurring maintenance.
- Change architecture freely where useful, but preserve business and legal
  behavior unless Luca explicitly approves a correction.
- Keep the applicable election-law text in comments close to translated
  scrutiny logic.
- Update the task list when work is completed or reveals a safer order or a new
  blocker. Put evidence and narrative in history, not in the task list.

- DO NOT RUN long acceptance campaigns by yourself. Give Luca the command to 
  launch them, then Luca will communicate the result. Compact, focused tests
  can still be run by yourself.

## Acceptance Output And Agent Reading

- Start with the gate's `report.json` or a resource campaign's `*.summary.json`.
  Read selected fields, failed checks or specific simulation IDs from the linked
  reports; do not dump full test reports, receipts, archives or large source files
  into tool output. Use targeted `rg` searches and bounded line ranges for code.
- Keep complete stdout/stderr, JSON reports, legal diagnostics and archives on
  disk. Console output should contain progress, counts, outcomes, timings and
  evidence paths; failure excerpts may be bounded, never the saved evidence.
- See [acceptance reporting](docs/acceptance-reporting.md) for file locations and
  selective-reading examples. Output changes must not relax acceptance criteria,
  omit failed simulation membership or trigger reruns of approved legal failures.

## Repository Map And Data Safety

- Application code and Node preparation live under `web/`; run npm commands
  there. Use [web workspaces](docs/web-workspaces.md) for task entry points and
  [production preparation](docs/data-preparation.md) for complete regeneration.
- Frozen JSON regression inputs/outputs under `test/fixtures/` retain historical
  R parity and approved legal failures. Preserve their checksum manifests;
  they are test evidence, never runtime or production-preparation inputs.
- Large generated politics and regional JSON artifacts are intentionally
  untracked. Regenerate them from the scripts when needed, and make dependent
  development tests skip clearly when they are absent. Release acceptance must
  require every production bundle and its dependent checks; missing data is a
  failure, not an accepted skip or a debug-data fallback.
- Do not edit generated defaults by hand. After regenerating a static snapshot,
  run its corresponding scenario-default and catalog generators.
- New preparation sources belong in `data/sources/`, derived artifacts in
  `data/derived/`; follow [`data/README.md`](data/README.md) and its pinned source
  manifest. Historical implementation references in migration history are not
  current commands; consult the pinned pre-retirement revision there if needed.
- Keep population reconstruction assumptions explicit and conserve the legal
  municipal census total. Missing fine geography may use labelled estimates;
  it must not silently become zero or be mistaken for an official seat decree.

## Web app architecture

- Keep the browser as the primary target. Use a static SvelteKit app, browser workers,
  deterministic seeded RNG, chunking, and columnar or typed-array structures
  where scale requires them.
- Target GitHub Pages hosting with GitHub Actions for Node/TypeScript data
  preparation, validation and static builds. Keep navigation, worker and data
  URLs compatible with a configurable project base path. Use the final
  release and publication procedures in [hosting](docs/hosting.md).
- Follow [legacy workflow contracts and verification](docs/legacy-workflow-contracts.md)
  when working on the applicable legacy workflows or parity boundaries.
- Keep the legal scrutiny core separate from UI components and worker
  orchestration. Keep algorithms modular and selectable through stable
  registries, even while only one implementation exists.
- Use Svelte 5 runes-mode practices: `$state` for local mutable state,
  `$derived` for computed state, and `$effect` only for presentational effects
  that does not mutate state. Remember that a derived can be overridden and it 
  will still update if the reactive values it depends on update; and that experimental async derived is enabled: take advantage of these facts to write simpler code.
  If you find the only way to achieve a result is mutating state inside an `$effect()`
  stop and describe the problem. Do it only if explicitly authorized.
- Keep election result aggregation in tested TypeScript presentation helpers,
  not in route components or worker orchestration. Derive chart structures from
  those result-table contracts.
- Keep generic export logic in `web/src/lib/core/result-export.ts`. Structured
  result exports must include both scenario and worker result; CSV remains
  table-oriented for spreadsheet review.
- Use `ScrutinyWarning.severity` consistently: `info` for normal run metadata,
  `warning` for issues that may affect interpretation, and `error` for failed
  execution paths. Present informational notes separately from warnings and
  errors.
- Pass operational errors across worker boundaries with a stable code and a
  plain diagnostic message. Use the shared
  [error contract](web/src/lib/core/operation-error.ts) and retain exception
  names, causes, and stacks for debugging.
- Write user-facing errors once at the UI boundary. Use a localized operation
  label and include a corrective action when known. Show field-specific errors
  by the affected control when its location is known. Announce status changes
  to assistive technology without moving focus, and keep diagnostic codes and
  messages available in the expanded status details.

- The vote generation algorithm should:
  - generate a plausible distribution of votes for each list in each municipality at the next political election with these properties (that must hold not only nationwide but also for each college), in this priority order:
    - limit generation of wildly extreme, non plausible results
    - the real results should have a sufficient likelihood in the generated distributions
    - the expected value of the generated distribution should be close to the real results, and preferably non sistematically biased
  - use the current membership table architecture to link components to historical and future lists
  - be applicable onto the actual italian political context
  - use information from past elections and polls
  - keep the computational time under 60 minutes in browser on this machine for fitting and 1000 simulations (vote generation + scrutiny), using an adequate number of workers.
- The scrutiny algorithms should follow the law as strictly as possible, adopting documented provisional fallback to overcome situations
  where a strict law application would prevent scrutiny completion. Ideally, given the same input of a real election (e.g. lists, votes, candidates...) it should return the real outcome (elected candidates).

## UI theming and styling

- Give each styling rule one owner. Prefer the simplest implementation that
  meets the interaction and accessibility requirements. Remove obsolete rules
  and components when replacing them.
- Define global theme variables in a single `web/src/lib/ui/token.css`, loaded
  by the root layout. Keep shared element defaults in a small, low-specificity
  `base.css`. Promote repeated values to a theme token when they represent the
  same role and should change together. Keep data-driven values, such as party
  colors and chart measurements, with their data.
- Prefer native HTML for controls, disclosures, dialogs, and other interactions
  it can handle simply. Use Bits UI for behaviors that native elements would
  require substantial code to provide. Use custom Svelte components for
  reusable UI that neither already provides. Extract a subcomponent when it
  has distinct state, substantial internal styling, or a clear reuse case.
- Keep internal styles scoped to the component that renders the markup. Parents
  own external placement, spacing, and available width. The root layout owns
  the shared page frame. When a child needs a visual value from its parent,
  expose a component-scoped CSS custom property with a default in the child.
- Style Bits UI parts and states through their documented data attributes. Use
  app-owned data attributes where needed to scope rules to a component,
  including on portaled content. Use data attributes for custom component
  variants or states where appropriate. Use the Bits UI `child` snippet with
  scoped CSS or the `style` prop when it fits the use case better. Forward the
  supplied props when rendering through `child`.

## Other general instructions

- Use `$...$` and `$$...$$` syntax for markdown math formulas.

