# Adopt the current European 2024 source archive

Resolved the [cold-download blocker](2026-12-16-european-source-download-investigation.md)
by adopting the current official `Europee-20240609.zip` publication. Both source
manifests now use the capitalized URL, 60,040,537-byte size and SHA-256
`89295a0e708fd91a158a088f6849346ec2b0c94d8d170ed7a3a3b61c09115187`.
Their review date is 16 December 2026. Existing cached originals were preserved
in the ignored investigation directory before installing verified new bytes.

## Source comparison

Compared every field of every municipal preference row in all five
constituencies, normalizing the two recorded dates from XLSX serials and CSV
day/month/year strings to the same representation. There were no added,
missing, reordered or changed records: all 12 columns matched throughout.

| Constituency | Candidate/municipality rows | Preference marks |
| --- | ---: | ---: |
| I | 660790 | 3321000 |
| II | 230242 | 2658059 |
| III | 174240 | 2994619 |
| IV | 381562 | 4529155 |
| V | 66048 | 2085625 |
| Total | 1512882 | 15588458 |

The municipal list-vote and outside-residence vote CSVs are byte-identical to
their old counterparts. SHA-256 respectively:
`656cdd31373b47d28d57c6408722f3a4571d4e607f759e6d6cf37294af1f7974`
and `6f18fa50a8b3a3bbcf5b556cfba6c501fea10841a24430777a071afab29e46b1`.

The old and new preference importers produced identical ordered observations
and audits: 93,984 municipality/list observations, 1,512,882 candidate rows,
15,588,458 preference marks and 23,290,624 list votes. The SHA-256 of the
newline-delimited JSON observations is
`faa60591759c69cc6d71fbb0966b2b8c3d7d9fea9c96bbc28145d25e34bd19bc`.
The baseline importer was extracted from the pre-change Git revision rather
than reimplemented for this comparison.

Detailed evidence, comparison scripts, old/new originals and cache-adoption
receipts are under ignored `data/derived/source-investigation-bcd9c304/`.
Start with `preferences-comparison.json`, `import-comparison.json` and
`outside-residence-comparison.json`; the supplied hosted failure remains
unchanged under `data/github-artifacts/`.

## Import contracts

- Shared European source definitions own exact current member paths. Workspace
  history reads the nested municipal votes; poll-history manifests identify
  both nested vote members, also consumed by fast-share preparation.
- Preference preparation consumes CSV records during parsing instead of keeping
  an additional complete CSV row table. It validates the constituency-specific
  headers, election and birth dates, required fields, numeric counts, gender,
  ballot joins and complete candidate rosters; duplicate candidate identities
  are rejected.
- CSV birthdays map to the same serials used by historical European person IDs.
  This preserves identities and fitted observations across the format change.
- Strict source checksums and the transport retry policy are unchanged. No
  automatic fallback, filename guessing or acceptance of unreviewed bytes was
  introduced. The old workbook reader remains available for source audits and
  its focused format tests; production European import no longer uses it.

## Dependent provenance

Regenerated the eight frozen calibration targets with
`npm run data:polls:calibration:freeze-results`; all lists, totals, shares and
candidate-only counts match the previous targets. Only the European archive
hash and member paths changed. Updated `results-pin.json` and the reviewed
six-category poll table's input-manifest checksum without changing any poll
observations.

Rebuilt and reviewed the authored default's exact dependency descriptors:
`historical`, `M01` and `M02` changed; all other descriptors stayed identical.
Only those descriptors were replaced, for both laws where applicable. Scenario
choices, memberships, references, model-law versions and historical origin
provenance were preserved. In particular, historical hashes recording the
origin of authored choices do not become hashes of a later acquisition.
The new source is `fast-share-source-v2-0f9f0b910815aa3abd2f827a830f6ca3025318ed3120f606ff88ab999547e6c0`;
the assembly model bundle is `r26-models-v1-945f39afb0e4`.
Its numerical model contents match the previous bundle exactly after excluding
the bundle/source version fields and preference-parameter provenance version;
see `model-comparison.json`. Production snapshots, reform defaults/models/editor
catalog, regional defaults and workspace descriptors were regenerated through
their producers, without editing generated contents by hand. Existing versioned
artifacts and saved user scenarios/results were preserved.

## Verification and release status

All checks ran locally under Windows and Node 24.20.0:

- The complete source and import comparisons above passed.
- A fresh isolated acquisition through the production downloader fetched and
  verified the new archive in one attempt (2.2 seconds). See
  `fresh-acquisition.json` and its log in the investigation directory.
- `npm run data:prepare` passed in 153.4 seconds, regenerating all 19 receipt
  artifacts, defaults and catalogs. `npm run data:check` passed in 48.4 seconds;
  every artifact identity matched the preparation receipt. Reports remain at
  `data/derived/production/{prepare,check}-report.json`, with complete command
  logs in the investigation directory. Receipt SHA-256:
  `19e28488698a0f4141b3d585515c2d23051506c72a814cdc0dbb20f558ba9a15`.
- Sixty focused tests passed without skips across European-source import,
  reform preference preparation, transport, fast-share source preparation,
  poll calibration, workspace snapshots and authored-default packaging. The
  packaging checks cover all four supported national law/model pairs. See
  `focused-tests.log` and `packaging-tests.log`.
- `npm run check:data` passed; `npm run check` reported zero errors and warnings.
  Relative documentation links and `git diff --check` passed.

Removed the resolved source blocker from TODO. No hosted reassessment, full
acceptance campaign, commit, tag or publication was performed. Luca must commit
and push this candidate, including the newly generated versioned JSON files,
then run **Hosting reassessment and Pages** on the updated branch with
`publish=false`, `extended=false` before merge. The previous failed run does
not include this fix. Cold/warm hosted acceptance remains required by the
[hosting procedure](../../hosting.md).
