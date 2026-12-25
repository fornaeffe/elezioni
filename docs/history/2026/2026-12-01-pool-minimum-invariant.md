# Enforce the minimum size of saved pools

[Scenario validation](../../../web/src/lib/politics/scenario/validation.ts)
rejects pools of fewer than two original components with `INVALID_POOL_SIZE`
at the pool's members field. This applies when loading saved drafts and
scenario files and when preparing execution. The editor disables individual
member removal at two members and still offers whole-pool removal.

[Execution input projection](../../../web/src/lib/politics/execution/inputs.ts)
again uses pool identities directly. Removed the filtering, singleton aliases,
and list membership and reference rewrites added by `a9add31`.

`npm run check` passed with zero diagnostics. The scenario, file,
workspace-controller, and execution tests passed (85 tests). Two Chromium tests
passed, covering pool creation, the removal limit, whole-pool removal, and the
advanced editor's existing pool rows.
