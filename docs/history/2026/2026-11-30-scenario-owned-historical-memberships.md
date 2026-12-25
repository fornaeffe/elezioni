# Scenario-owned historical memberships

The common politics scenario and its two historical catalogue pins moved to
schema v2. The authored default owns all component identities, election and
poll option memberships, and M01 fractions. The editor changes those rows
directly. Historical preparation publishes the observation data and retains
the existing count reconstruction, availability and sample policies.

The installed default was converted once. All 735 memberships and M01
fractions match the previous effective values. M01 and M02 use the same
component set for 731 options. Four special Senate choices keep explicit M01
allocations alongside their grouped M02 identities. The new
[membership guide](../../politics-default-memberships.md) records the rationale
and citations. Future sources require authored memberships before use.

The [offline conversion workflow](../../common-politics-scenario/files.md#upgrade-files-from-the-previous-public-release)
verifies the prior historical pin. It migrates supported v1 drafts against
equivalent v2 observations and preserves recorded execution identities and
numeric state in converted archives. One original M01 archive and one original
M02 archive were converted and checked. The app accepts the v2 scenario format.

Production preparation and data checks passed. M02 national, municipal profile
and paired input keys match the previous release. Focused Node tests and a
Chromium editor test passed, including direct edits to election and poll
memberships. Type checks passed. The local generated v1 assets were moved
outside the served tree.

The first release run passed data and type checks, then stopped on the CP-01
M01 replay. Side-by-side replay of the seven cases confirmed identical votes,
candidatures, preferences and warnings in all 21 successful draws, plus the
same restricted-case error. The v2 snapshot key changed the provenance in the
ballot and preference records. The focused test now compares the full records
against the [versioned M01 fixture](../../../web/tests/fixtures/common-politics-baseline-m01-v2.json).
The original CP-01 fixture remains the record of the original inputs and outputs.
The focused replay and preparation type checks passed.

The next release run passed all 1,390 unit tests and the static build, then
reported a Firefox page error after restoring the scenario from an imported
session. [The workspace](../../../web/src/lib/politics/CommonPoliticsWorkspace.svelte)
now mounts the editor once the controller is ready and reads its current
scenario directly on each remount. The existing editor reset still runs when
restoring a session. Svelte checks passed, and the production Firefox
Rosatellum/M02 archive workflow passed at `/elezioni` with three draws and
zero page errors.

## Release acceptance

On 2026-11-30, `npm run acceptance:reform` passed on Windows with Node 24.20.0
under policy `focused-browser-v3`. The release report records successful
production data checks, preparation and application type checks, and static
builds at `/elezioni` and `/`. All 1,390 unit tests and 93 browser checks
passed. The browser checks comprised 89 general cases, two production archive
workflows, one editor cancellation case and one root routing and worker smoke
test. The reports record zero skips and all browser checks passed on their
first attempt.

Evidence is in `data/derived/acceptance-release/report.json` and its linked
unit and browser reports.
