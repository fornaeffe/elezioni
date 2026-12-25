# Extend the source mirror to the Bolzano annexes

Hosted revision `246afa5472cbc819d6bbcf306f9a95d2c44684ae` acquired
`camera-a1` from GitHub successfully, then failed in preparation on
`bolzano-annex-4` with three `UND_ERR_CONNECT_TIMEOUT` attempts over 98.4 seconds.
The report and log are retained under the matching `data/github-artifacts/`
hosting summary/evidence directories. No application acceptance had started.
Direct local requests for both annexes returned HTTP 200 and matched the pinned
sizes and SHA-256; this does not establish their reachability from GitHub runners.

Updated `data/source-mirrors.json` to select `sources-geography-2022-v2` with
all five previous geography assets plus `bolzano-annex-4.html` and
`bolzano-annex-5.html`. The existing acquisition implementation handles both
annexes without new transport branches. Official URLs and byte pins remain
unchanged. The published v1 release and its prepared notes are preserved.
Updated the [publication procedure](../../source-mirrors.md), hosting/data guides,
active TODO and [v2 release notes](../../releases/sources-geography-2022-v2.md).

Verification: 41 focused tests passed across downloader and preparation tests,
including acquisition of each annex from the v2 release URL. `npm run check:data`
passed. `npm run data:mirror -- local` verified all seven files against their
original manifest pins: 98,635,400 bytes total. `git diff --check` passed.

The v2 release has not been created or uploaded; no commit/push, full preparation,
acceptance campaign or site publication was performed. Luca must publish all
seven assets in v2, run `npm run data:mirror -- remote`, then push these changes
and launch the hosting campaign. The current workflow already selects mirror
acquisition and needs no further change.
