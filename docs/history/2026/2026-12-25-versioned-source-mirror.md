# Versioned GitHub Release mirror for government geography sources

Prepared acquisition through GitHub Release `sources-geography-2022-v1` for the
five files from `www.riformeistituzionali.gov.it`, following repeated connection
timeouts during hosted preparation at revision `131326f`.

`data/source-mirrors.json` owns acquisition configuration separately from the
source manifest's official URLs and byte pins. The existing downloader selects
the mirror with `ELEZIONI_SOURCE_ORIGIN=mirror`; both workflow preparation jobs
set it. Other sources keep upstream URLs, local commands default to upstream,
and verified caches/repository sources keep their precedence. Logs identify the
chosen URL; mirror requests omit upstream headers. Missing/changed assets fail
without upstream fallback or partial cache files. Cold/warm checks are retained.

Added `npm run data:mirror -- local|remote` to verify local originals before
upload and anonymously download/verify published assets without using caches or
writing generated data. [Publication instructions](../../source-mirrors.md)
cover CLI and website operations, with prepared release notes and an active TODO.

Verification: 39 tests passed across downloader and preparation tests;
`npm run check:data` passed. Local verification matched all five manifest pins,
98,611,344 bytes total. Existing source/provenance manifests were not changed.
Implementation hashes may change because preparation code changed; no claim of
unchanged generated artifacts or full acceptance is made.

No release/tag was created or uploaded, no commit/push or site publication was
performed, and no full preparation/acceptance campaign was launched. Remote
verification remains pending publication by Luca. Publish the source assets
before pushing the workflow change, then verify remote downloads and launch the
hosting campaign on the resulting revision.
