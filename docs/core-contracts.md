# Shared TypeScript contracts

Use this map when changing shared types or diagnosing generation fingerprints.
Paths below are relative to `web/src/lib/core/`. Import the owning module
directly; there is no aggregate `types.ts` barrel.

Generators that emit TypeScript imports must use these same owning modules;
the regional defaults generator emits `core/scenario-types`.

| Responsibility | Module |
| --- | --- |
| Election kind and preparation provenance | `election-types.ts` |
| Previous-law and regional scenario contracts | `scenario-types.ts` |
| Ordinary list versus candidate-free residual category | `list-kind.ts` |
| Shared scrutiny diagnostics | `diagnostics.ts`, `diagnostic-details.ts` |
| Application result tables | `result-table.ts` |
| Application simulation results and timings | `simulation-result.ts` |
| Simulation worker requests and messages | `simulation-protocol.ts` |
| Storage descriptors and table cells | `result-storage-types.ts` |
| Stored session records | `result-record-types.ts` |
| Scenario union supported by result archives | `export-scenario.ts` |

Keep the existing law/model-specific contracts in their domain modules. Shared
contracts do not replace the common-politics scenario schema, generation inputs
or scrutiny outputs. `SimulationResult` is an application envelope, not the
legal scrutiny result.

## Dependency direction

Generation and scrutiny may use domain/scenario contracts and diagnostics. They
must not depend on result tables, application result envelopes, worker transport,
result presentation or persistence. Result envelopes may reference storage
descriptors. IndexedDB operations in `result-store.ts` and `statistics-cache.ts`
consume contracts; contracts must not import those implementations. Likewise,
`ExportScenario` does not belong to the result serialization implementation.

Legacy scenario validation and adaptation still use `presentation-metadata.ts`
to preserve scenario names, colors and compatibility. These scenario metadata
are distinct from result tables, charts and stored statistics.

## Verification and release identities

The fingerprint follows transitive file imports, including type imports. It
retains the lockfile, Node tsconfig and existing normalization and hashing rules.
Do not exclude type imports to conceal an architectural dependency.

`implementationSources()` in
`web/scripts/data-preparation/fast-share-release-io.ts` exposes the same traversal
used by the fingerprint. The focused boundary tests check the unified generator,
M02 and reform scrutiny against application dependencies:

```powershell
# From web/
npm test -- scripts/data-preparation/generation-boundaries.test.ts scripts/data-preparation/fast-share-release-io.test.ts
```

Moving contracts changes fingerprinted source bytes, so an already installed
fast-share candidate requires regeneration even when data formats and numerical
behavior are unchanged. Follow [production preparation](data-preparation.md)
before rerunning extended acceptance.
