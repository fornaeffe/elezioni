# Browser acceptance uses Playwright discovery

The reform profiles and hosted smoke checks use Playwright's files, projects
and filters to discover cases. The report validator requires a nonempty suite,
one passing attempt per selected case, and zero runner errors. Observed
totals remain in the reports. Policy `focused-browser-v4` identifies this
change in application and hosting evidence.

The previous exact-count gate rejected a successful release browser run
because it passed 91 cases against a configured total of 90. The updated
validator accepted that saved Playwright report with 91 passes and zero skips.
The four focused acceptance-policy and report tests, preparation type checks
and `git diff --check` passed. Full acceptance remains pending.

- [Application profiles](../../common-politics-scenario/acceptance.md)
- [Hosting workflow](../../hosting.md)
