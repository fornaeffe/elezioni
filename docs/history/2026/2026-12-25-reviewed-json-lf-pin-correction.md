# Correct reviewed JSON line endings and the authored historical pin

Implemented Luca's approved correction to the
[hosted historical-pin mismatch](2026-12-25-authored-historical-pin-line-endings.md).
Aligned the existing working copies of four reviewed JSON files with committed
LF bytes: the geography/reform/source-policy manifests and poll refinements.
Only poll refinements affected the historical source identity. Extended
`.gitattributes` to require LF for the two root source manifests as well; existing
rules already covered the other reviewed inputs. Parsed JSON and original source
checksums were not changed.

## Preventive validation

Added `reviewed-inputs.ts`, owning the existing eight reviewed-input paths and a
byte-preserving JSON reader. CRLF/CR is rejected with
`REVIEWED_JSON_LINE_ENDINGS`, the affected path and corrective action; the reader
does not silently normalize provenance bytes. Both production pipeline commands
check these inputs before downloads/generated writes, and `releaseInputs()` does
so before acquisition/cache lookup. Direct poll/refinement/early-input readers
use the same guard, including the byte checks of early input pins. Original
downloaded sources retain the separate size/SHA-256 contract.

Regression coverage includes exact LF bytes/hashes, CRLF and bare CR rejection,
escaped control characters, unchanged rejected files, checks before source/cache
work, and direct poll-preparation entry points. Reviewed-input documentation now
describes the LF checkout contract and the fact that attributes do not necessarily
rewrite older working files.

## Reviewed descriptor update and regeneration

Built all authored dependency descriptors from normalized inputs and compared
them before writing. Exactly one changed: `data.historical`. The new source is
`fast-share-source-v2-773cede852e102dd4be9cbfa091301be927638aa4fe0eea06b7e1520eb33a43a`;
its 3,776,164-byte historical asset SHA-256 is
`171bc9f5c030610f72346be301182abc82138db4157383870ecb893daec58f0a`, exactly
matching the earlier isolated reproduction using Git blobs. Updated only that
authored descriptor after schema and built-asset validation, then regenerated
through `npm run data:prepare` and checked with `npm run data:check`.

Explicit comparison verified the complete historical payload is identical and
the authored scenario is unchanged outside `data.historical`. Model-law versions,
all other dependency descriptors, user selections and historical membership
provenance remain unchanged. The earlier historical asset remains available
locally and matches its old pin. No saved user scenario/result was rewritten.

## Verification and release status

All checks ran locally on Windows with Node 24.20.0:

- `npm run data:prepare` passed in 82.4 seconds, producing all 19 receipt artifacts.
- `npm run data:check` passed in 23.1 seconds; every artifact identity matches
  preparation. Both receipts have SHA-256
  `31fd13aa688d63be4d00bda3f9fe939e9fa3f9ff2f5b734ba9b781854a5098c5`.
- Seventy-seven focused tests passed without skips across reviewed inputs, polls,
  fast-share source preparation, original-source acquisition, downloader and
  authored production packaging. Packaging covers all four national law/model
  pairs and retains rejection of incompatible/corrupted data.
- `npm run check:data` and `git diff --check` passed.

Receipts remain in `data/derived/production/{prepare,check}-report.json`. Complete
logs, original CRLF evidence, descriptor comparison and preservation checks are
under ignored `data/derived/authored-pin-investigation-55a71ff/`, particularly
`eol-normalization.json`, `authored-pin-update.json`, `preservation-check.json`,
`prepare-fix.log`, `check-fix.log` and `focused-fix-tests.log`.

Removed the resolved source/pin blocker from TODO. The v3 mirror configuration
and release asset list are unchanged. No hosted/Linux rerun, full acceptance
campaign, commit/push or publication was performed. After committing/pushing this
candidate, Luca must run **Hosting reassessment and Pages** with
`source_diagnostics=off` and `publish=false`; the previous failed revision does
not include this correction. Hosted cold/warm acceptance remains required.
