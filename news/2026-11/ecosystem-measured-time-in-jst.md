# The ecosystem page shows the measurement time in both JST and UTC

The ecosystem compatibility page used to say only which day the parity ledger
was measured on. The sweep's rollup now records the UTC instant it ran as
`generated_at` in `ecosystem/summary.json`, and the page shows it in JST and
UTC together, the current language's zone first: `measured: 2026-11-28 18:30
UTC (2026-11-29 03:30 JST)` in English, `計測時点: 2026-11-29 03:30 JST
(2026-11-28 18:30 UTC)` in Japanese, following the language switch. The per-distribution records stay day-granular
(ADR-0085 D7, so a same-day re-run still rewrites no record); the time is only
shown when the summary is the rollup of the newest records' day, and the page
falls back to the bare date otherwise, including for every ledger written
before this change.

The page's provenance line also now describes the newest record in the ledger
rather than whichever record file happened to be read last.

The time formatting is a shared helper in `site/assets/i18n.js`
(`formatInstant`); the benchmark dashboard keeps an inline copy because it must
also work as a self-contained file.
