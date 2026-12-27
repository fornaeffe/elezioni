# Separate shared contracts from result persistence

## Cause and change

Extended acceptance stopped at `RELEASE_IMPLEMENTATION_MISMATCH`. The release
fingerprint included `core/statistics-cache.ts` through the type dependency
`SimulationResult.storage -> result-store.ResultStorage`. The majority branch's
new sample accessor therefore invalidated a previously prepared candidate.

Replaced `core/types.ts` with directly imported contracts for elections,
scenarios, diagnostics, result tables, application results and worker transport.
Moved `ListKind` out of scenario-editing helpers. Extracted storage descriptors,
stored records and the export-scenario union from their I/O implementations.
Updated application, preparation and test consumers without a compatibility
barrel. See the [contract map](../../core-contracts.md) for ownership and rules.
Updated the regional-default compiler's emitted import and regenerated that
TypeScript module using its compiler; its scenario values remain unchanged.

The unified generator's fingerprint graph shrank from 123 files to 73. It no
longer reaches result storage, statistics caches or application result contracts.
Existing scenario presentation metadata remain in legacy validation/adaptation;
this work preserves their behavior and does not redesign the scenario formats.

Extracted `implementationSources()` from the existing fingerprint function so
the architectural tests use the exact release traversal. Type imports, lockfile,
tsconfig, newline normalization, sorting and identity algorithm remain unchanged.
Tests prevent generation/scrutiny from reaching application result layers and
contracts from reaching persistence implementations. A synthetic fixture checks
that changes to transitive type imports still invalidate identities while
unrelated files do not.

## Verification

From `web/`:

- `npm run check:data`: passed.
- `npm run check`: zero errors and warnings.
- `npm run build`: passed, including static output and worker bundles.
- Focused Vitest run: 6 files, 79 tests passed. Files:
  `generation-boundaries.test.ts`, `fast-share-release-io.test.ts`,
  `other-list.test.ts`, `result-export.test.ts`, reform `generation.test.ts`
  and `scenario-editor.test.ts`.
- Svelte MCP autofixer: no issues in the changed components; existing optional
  suggestions in `RegionalErWorkspace.svelte` were left outside this refactor.
- Compared transpiled declarations for all 75 modified source files, excluding
  imports/re-exports and comments: no runtime declaration changes.
- `git diff --check`: passed.
- Regional-default compiler and its `--check`: passed.

No database migration, archive/schema change, production-data preparation or extended
acceptance campaign was performed. The source moves necessarily change the
generation fingerprint. Luca must regenerate production data with
`npm run data:prepare`, then run `npm run data:check` and
`npm run acceptance:extended`, stopping on any failure. Pending verification is
tracked in `TODO.md`; this record does not claim release acceptance.
