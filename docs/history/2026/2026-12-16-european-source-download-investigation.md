# European 2024 source download failure

Inspected the cold report and preparation log supplied under
`data/github-artifacts/hosting-{summary,evidence}-bcd9c3049082f2e4d278307137175497eaed74ad/`.
The hosted revision failed in preparation after 115.5 seconds, before application
acceptance or payload staging. The failed source was `european-2024`.

## Live findings

The pinned lowercase URL still returned HTTP 404 during this investigation.
The 2019 European archive on the same host returned ZIP bytes successfully.
The [official catalog](https://elezionistorico.interno.gov.it/eligendo/opendata.php)
now declares `europee/Europee-20240609.zip`. Its download redirects to the
[capitalized DAIT URL](https://dait.interno.gov.it/documenti/opendata/europee/Europee-20240609.zip),
which succeeded. This establishes a current path difference, not when or why
the ministry replaced the publication.

The replacement is not the pinned archive:

| Archive | Bytes | SHA-256 |
| --- | ---: | --- |
| Pinned local original | 123034781 | `1ea7b128447208691427af01443c9ba7b4bfc8d9e07cee361a9f87b3def460a5` |
| Current official download | 60040537 | `89295a0e708fd91a158a088f6849346ec2b0c94d8d170ed7a3a3b61c09115187` |

The current ZIP places members under `Europee-20240609/` and replaces municipal
preference XLSX workbooks with CSV files. The municipal list-vote CSV is
byte-identical after accounting for the new member path: SHA-256
`656cdd31373b47d28d57c6408722f3a4571d4e607f759e6d6cf37294af1f7974`.
Preference-record equivalence has not been established. Both the reform-model
manifest and poll-history manifest reference the old URL and archive pin;
preference preparation, workspace history and poll-history import need review
before adopting the current archive. URL-only or checksum-only changes are
insufficient.

Downloaded investigation evidence and selected member hashes are retained in
ignored `data/derived/source-investigation-bcd9c304/comparison.json`, beside the
current archive. Existing source caches were not replaced.

## Retry policy and next work

`source-download.ts` allows up to three attempts for HTTP 408, 429, 500, 502,
503 and 504 and selected transport errors, within a shared 180-second deadline.
HTTP 404 is deliberately terminal; `attempt=1/3` denotes the maximum attempt
budget, not three mandatory requests. A dedicated test checks that HTTP 404
is requested once. All 21 downloader tests passed in this investigation.

Keep the retry policy and strict byte checks. Prefer a reviewed adoption of the
current official archive after comparing all consumed preference records and
regenerated outputs. Alternatively, preserve the original pinned bytes through
an explicitly reviewed acquisition mirror; a local cache alone cannot unblock
a fresh hosted runner. No manifest, importer or workflow changes were made,
and no preparation or acceptance campaign was run.
