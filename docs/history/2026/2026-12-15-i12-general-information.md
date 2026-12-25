# I12 territorial eligibility as general information

`I12_TERRITORIAL_ELIGIBILITY` now describes the scenario's filing coverage as
global information, rather than a warning attributed to individual simulations.
It appears when at least one candidate-bearing list lacks an ordinary slate in
an ordinary territory of a renewed chamber, regardless of votes, admission or
scrutiny completion. The candidate-free Other category does not trigger it.

Scrutiny and presentation share the coverage predicate and diagnostic definition
in `territorial-eligibility.ts`. Scrutiny emits one informational notice without
simulation or chamber attribution. Presentation derives it from scenario coverage
with the shared context, suppressing repeated scrutiny events across drains and
separate computation tasks. It therefore contributes no affected simulations.
The legal eligibility predicate and seat allocation behavior are preserved.
Existing saved archives are not rewritten.

Verification: 37 tests passed across territorial eligibility, composed scrutiny,
result presentation and worker computation. Coverage includes absent and complete
filing, zero votes, Other, renewed-chamber selection, diagnostic table scope,
simulation-summary exclusion, repeated drains and context suppression.
`npm run check` reported zero errors and warnings. No long acceptance campaign
was run.
