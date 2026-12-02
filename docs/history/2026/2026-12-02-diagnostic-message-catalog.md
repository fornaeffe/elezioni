# Diagnostic message catalog and archive migration

The [Italian catalog](../../../web/src/lib/results/diagnostic-copy.ts) supplies
titles, stable group descriptions and readable occurrence details. Its
formatters use facts recorded by the producer. Summary, context, affected IDs
and CSV use the same matcher. The original message remains in the archive and
continues to identify exact reasons in diagnostic reports.

The application reads [Diagnostic events v2](../../politics-reform-2026-messages.md).
The [offline converter](../../common-politics-scenario/files.md#upgrade-files-from-the-previous-public-release)
upgrades files from public commit `f6e634e`. It keeps simulation membership,
original text, counts and execution identity, and replaces positional seat
notice codes with semantic codes. It recovers I07 recovery and seat-source
facts where present in the released wording. Other unavailable facts are
omitted. A legacy aggregate alone cannot prove membership.

Verification covered Svelte and preparation types, 199 focused unit tests,
two Chromium diagnostic UI tests, and the Chromium M01 result lifecycle and
archive round trip. Migration checks compared 165 M01
events and 16 M02 events from release-format archives against their converted
rows and confirmed identical electoral tables and session membership. The
standalone-result check recovered an injected released-format I07 occurrence.
Production preparation regenerated the bundles after the code change
invalidated the previous implementation fingerprint. The subsequent
`npm run data:check` verified all 19 artifacts.
