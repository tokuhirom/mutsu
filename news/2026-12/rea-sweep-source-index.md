# REA-only sweep records name their real source index

The REA-only ecosystem sweep (ADR-20342) replaces the index's measurement
targets with the REA-only set before it measures anything, and the record
writer derived `source.index` from that same set. Every record of the
2026-12-06 run therefore claimed `"index": "fez"` while its tarball URL pointed
at the REA archive, so the per-distribution provenance the ADR requires was
wrong for all 916 records.

`Index` now keeps the fez membership it was loaded with (`fez_names`), and
`source_index()` reads that instead of the mutable target set. The sweep's
self-test pins that a REA-only target is recorded as `rea` and a fez target
as `fez` after the target swap.
