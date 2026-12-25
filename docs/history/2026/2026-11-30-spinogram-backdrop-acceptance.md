# Spinogram backdrop acceptance

The release browser suite stopped at the spinogram backdrop assertion in
[the reform statistics test](../../../web/tests/e2e/reform-statistics.spec.ts).
The Playwright trace showed that the dialog was still closed when the backdrop
click began. The dialog opened immediately afterward, once the chart had
rendered and the component called `showModal()`.

The test now waits for the visible dialog before clicking the backdrop.
Three consecutive Chromium runs passed against the `/elezioni` production
build, including backdrop dismissal and focus restoration. The general browser
suite then passed in the
[full release run](2026-11-30-scenario-owned-historical-memberships.md#release-acceptance).
