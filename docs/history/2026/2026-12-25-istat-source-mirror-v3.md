# Add the three audited ISTAT originals to mirror version 3

Luca approved extending the mirror after the
[complete hosted audit review](2026-12-25-complete-source-download-diagnostics.md#hosted-audit-reviewed).
Updated `data/source-mirrors.json` to select `sources-geography-2022-v3`,
preserving all seven v2 assets and adding `municipalities-2021.json`,
`legal-population-2021.csv` and `submunicipal-geography-2021.zip`. These are all
three failed acquisitions identified by the hosted audit, rather than a broader
change to the source tracking policy. Original source URLs, sizes and checksums
remain unchanged; the acquisition implementation and workflow need no new branch.

Updated the [publication procedure](../../source-mirrors.md), current hosting,
preparation and diagnostic guides, and active TODO. Added the
[v3 release notes](../../releases/sources-geography-2022-v3.md) with all ten
asset names, sizes and SHA-256 values. Existing v1/v2 notes and published releases
are preserved. The new release must contain all ten assets, not just the three
additional files.

Verification: 50 focused downloader, audit/helper CLI and preparation tests
passed, including routing all three ISTAT additions to v3 asset URLs.
`npm run check:data` passed. `npm run data:mirror -- local` verified all ten
originals against the unchanged source manifest, totaling 111,980,640 bytes.
`git diff --check` passed.

No release/tag was created or uploaded, no commit/push or site publication was
performed, and no new hosted audit or full preparation/acceptance campaign was
launched. Luca must publish the ten v3 assets, verify with
`npm run data:mirror -- remote`, then push the mirror configuration and dispatch
ordinary hosting acceptance with `source_diagnostics=off` and `publish=false`.
