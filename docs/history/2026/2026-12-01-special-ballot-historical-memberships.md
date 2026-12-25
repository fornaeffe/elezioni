# Historical memberships for special ballots

Reviewed the Valle d’Aosta and Trentino-Alto Adige historical ballot choices
in the authored common politics scenario. Fifty rows now reuse the ordinary
national identities or identify documented members of joint tickets. Fifteen
named components cover participants with no existing identity. They join
`historical-rest` for M02. M01 reuses ordinary allocations where available
and records estimates for joint tickets. The exact Team K correspondence
to its future fallback remains in use. The
[membership guide](../../politics-default-memberships.md#special-ballots)
records the evidence and assumptions.

The catalogue now records distinct offered sets derived from original
election observations. Scenario validation and the editor check conflicts
within those sets. The compilers retain the same per-observation overlap
check and accept several historical members for a special ticket. M02 keeps
each observed count together.

Checked the membership changes against the original observations across all
catalogued elections and found no overlapping components within an
observation. M01 prepared and ran simulation 1 for both laws. Production
preparation rebuilt M02 and its release check completed reform scrutiny with
588 filled seats. The focused unit run passed 63 tests, including the frozen
M01 replay and authored packaging. Both type checks, production data
verification and the Chromium source-membership editor test passed. The full
release acceptance matrix was outside these focused checks. The
[offline conversion workflow](2026-12-01-public-politics-file-migration.md)
covers the transition from the public release.
