# Preserve LF in versioned reform JSON

`data:prepare` stopped while publishing `r26-models-v1-945f39afb0e4.json`:
`writeVersion()` rejected an apparent immutable-content change. The freshly
generated file matched Git `HEAD` exactly; the working copy differed only by
343 CRLF terminators introduced with `core.autocrlf=true`.

Added `web/src/lib/politics/reform-2026/data/*.json text eol=lf` to
`.gitattributes`. Normalized the four affected working files: the generation
catalog, defaults `4f59cc3fc099`, editor `5b6bc155e3e6` and models `945f39afb0e4`.
Before writing, verified that replacing CRLF with LF reproduced each file's
exact committed bytes. Verified the written bytes afterward. No JSON values,
version identities or immutable-write protections changed.

Git attributes and working-copy line endings were checked. Production
preparation, data checks and extended acceptance remain for Luca to run, as
requested; the existing pending-verification item in `TODO.md` remains open.
