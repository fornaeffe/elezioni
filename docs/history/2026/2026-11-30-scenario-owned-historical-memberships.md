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

The [offline converter](../../common-politics-scenario/files.md#upgrade-v1-files-offline)
verifies the prior historical pin. It migrates supported v1 drafts against
equivalent v2 observations and preserves recorded execution identities and
numeric state in converted archives. One original M01 archive and one original
M02 archive were converted and checked. The app accepts the v2 scenario format.

Production preparation and data checks passed. M02 national, municipal profile
and paired input keys match the previous release. Focused Node tests and a
Chromium editor test passed, including direct edits to election and poll
memberships. Type checks passed. The local generated v1 assets were moved
outside the served tree. Full release acceptance remains in [TODO](../../../TODO.md).
