# Browser acceptance counts

Release acceptance received 89 general browser results, all passed on their
first attempt. The coordinator still expected the 70 cases discovered when
`focused-browser-v2` was introduced. Playwright discovery at that revision and
at the current revision showed a net increase of 19 general cases across app
status, the politics editor, reform messages, the Emilia-Romagna workspace and
the workflow selector.

The coordinator now uses `focused-browser-v3`, requiring 85 development cases
or 89 release general cases. Playwright discovery confirmed four production-only
general cases and the existing dedicated suite counts. The exact count and
first-attempt pass checks remain in force. The
[application profiles](../../common-politics-scenario/acceptance.md) and
[hosting guide](../../hosting.md) record the revised totals.

The updated validator accepted the saved results for all 89 general cases and
both representative archive workflows. Focused acceptance tests and
`npm run check:data` passed. The revised counts were verified in the
[passing full release run](2026-11-30-scenario-owned-historical-memberships.md#release-acceptance).
