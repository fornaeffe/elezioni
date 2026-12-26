# Default palette test and preparation type checks

The extended acceptance report stopped at `preparation types`: the palette test
assigned to the readonly `color` property after commit `dc84986` removed its
previous `any` cast. The failure was reproduced with `npm run check:data`.

Updated `web/scripts/workspaces/politics-default.test.ts` to compare the cloned
FDI list's value and object identity against the authored list and a second
factory result. This checks clone independence without mutation or type casts
and preserves the scenario's readonly contract.

Verification from `web/`:

- `npm run check:data`: passed.
- `npm test -- scripts/workspaces/politics-default.test.ts`: all five tests passed,
  including the production packaging tests; no skips.
- `git diff --check`: passed.

The full extended acceptance campaign was not rerun; Luca retains that check.
