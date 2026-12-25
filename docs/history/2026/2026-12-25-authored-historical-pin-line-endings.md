# Diagnose authored historical pin mismatch across checkouts

The diagnosis below was subsequently addressed by the approved
[LF input and pin correction](2026-12-25-reviewed-json-lf-pin-correction.md).

Downloaded summary and full evidence for
[hosting run 51716876071](https://github.com/fornaeffe/elezioni/actions/runs/51716876071)
at revision `55a71ffa494a33f7e79a12028feaad4d430b47c8` using GitHub CLI. Artifacts
are retained under `data/github-artifacts/hosting-{summary,evidence}-55a71ffa494a33f7e79a12028feaad4d430b47c8/`.
Read `cold/report.json` first, then selected preparation log sections. Preparation
failed after 213.4 seconds in `validateBuiltPoliticsAssets`, with
`INCOMPATIBLE_AUTHORED_PIN: historical`. All 31 original-source entries had already
been verified; source acquisition and the v3 mirror were not the failing stage.

## Root cause and focused reproduction

`prepareSharePolls()` records the SHA-256 of raw bytes from
`data/sources/fast-share/poll-refinements.json`. The working file is 3,006 bytes
with 120 CRLF line endings; its Git blob is 2,886 bytes with LF endings. The
parsed JSON values are identical, and replacing CRLF with LF reproduces the Git
blob exactly. `git ls-files --eol` reports `i/lf w/crlf attr/text eol=lf` even
though `.gitattributes` already requires LF for this path. The current reviewed
historical pin was generated from the existing CRLF working file. A clean hosted
checkout reads the committed LF bytes and therefore produces a different source
provenance hash and historical asset identity.

| Bytes used | Refinement SHA-256 |
| --- | --- |
| Local CRLF | `6f285af3d5d55d7a51fe82bfee7558c2eaec422a1cd6cd9ae27bf8ba82257ab5` |
| Git LF | `260388f65a235dcdb2af0edc7f87a4b2fc0db62c6561496473a24ad3273a4b7f` |

Ran only focused historical-source preparation twice, using the existing verified
original caches and writing investigation evidence outside production. Fresh
preparation with current local files took 17.7 seconds and exactly reproduced
the authored source `fast-share-source-v2-0f9f0b910815aa3abd2f827a830f6ca3025318ed3120f606ff88ab999547e6c0`
and historical asset SHA-256
`6381f1b808324577ce9ea1cd7ed528d7d481d803b2ca3b3a607f338672d48031`.

Created an isolated JSON input tree from the committed Git blobs, without
changing the real working files, and repeated source preparation in 17.4 seconds.
This produced `fast-share-source-v2-773cede852e102dd4be9cbfa091301be927638aa4fe0eea06b7e1520eb33a43a`
and historical asset SHA-256
`171bc9f5c030610f72346be301182abc82138db4157383870ecb893daec58f0a`.
Both assets have 3,776,164 bytes. The entire observation/geography/poll/event
payload is identical. The only source-version difference is the refinement
file's raw hash; changing that one entry and recomputing the envelope ID exactly
reproduces the second source. This reproduces the identity failure using Git's
input bytes; it is not a new Linux or hosted acceptance run.

Evidence is in ignored `data/derived/authored-pin-investigation-55a71ff/`:
`local-comparison.json`, `line-ending-comparison.json`,
`git-checkout-comparison.json` and the two generated source envelopes. No original
cache, authored pin, installed generated asset or acquisition configuration was
changed.

## Proposed correction and limits

Retain strict pin validation. Align the local reviewed JSON with its existing LF
checkout contract, then review/regenerate the affected authored descriptors and
dependent generated files through their producers. Add a focused checkout/line
ending regression check so a clean-clone mismatch is caught before long hosting
acceptance. Preserve saved scenarios/results and the earlier versioned assets.
Any broader change to raw-byte provenance hashing needs separate contract review.

Only diagnosis and documentation/task updates were performed. No runtime fix,
pin update, full production preparation, acceptance campaign, commit/push or
publication was performed. The v3 source release needs no additional assets for
this failure.
