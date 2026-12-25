# Offline migration from the public politics release

The current catalogue is built directly with the original offered choice
sets. Production preparation, receipts and Pages staging use only the
current catalogue. This removes the requirement to reproduce the interim
development catalogue byte for byte.

The [offline command](../../common-politics-scenario/files.md#upgrade-files-from-the-previous-public-release)
replaces the previous membership converter. It targets national politics
files from public `main` at `f6e634e`. The
[migration data](../../../data/migrations/politics-main-f6e634e.json) contains
735 default option memberships extracted from the source with the SHA-256
pinned on that revision. The normalized v1 observation payload was compared
with the current v2 observation payload before the mapping was recorded. The
command and mapping are kept in the repository outside the hosted payload.

Drafts retain their effective memberships and settings and advance to the
current observation and catalogue pins. Results and archives preserve
their original execution provenance, result rows and fitted bytes. The
converter validates staged archives through the app's streaming importer.
The `--draft` option extracts an editable scenario from an original archived
run or result. Output publication refuses to overwrite an existing file.

Converted an edited draft, a standalone result, and public-format M01 and
M02 archives. Compared result payloads, sessions, execution identities and
M02 fitted bytes with the originals. The converted and extracted drafts
passed validation with the current catalogue. An archive with an
out-of-scope historical pin was rejected, and an existing destination
remained byte-identical after a failed overwrite attempt. Data preparation
and verification passed without recreating the interim catalogue.
TypeScript preparation checks and local Pages staging passed.
