# Removed the per-simulation provisional seat condition

The Reform 2026 scrutiny result no longer declares or populates the
`provisional-seats` condition. The seat-table source applies to the whole
run. `R26_SEAT_SOURCE` reports it once, and the archive metadata table
records the seat-table provenance by chamber. Existing archives retain
their original metadata.

The regression test now checks the seat-table provenance on the scrutiny
result and the single general notice in presentation. All 57 focused
tests passed, as did `npm run check` and `npm run check:data`.
The change invalidated the production implementation fingerprint.
`npm run data:prepare` regenerated the local candidate. The subsequent
`npm run data:check` verified 19 production artifacts and reproduced the
preparation receipt hash.
