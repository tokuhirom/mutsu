# The REA-only sweep runs nightly and is shown on the ecosystem page

The sweep of distributions that are only in the Raku Ecosystem Archive (not in
zef) now runs every night instead of twice a week, and each complete run is
kept on its own `rea-data` branch by `scripts/rea-rollup.py`. The ecosystem
page shows the REA-only pass rate in a separate section, with the
distributions that regressed (green in an earlier run, not now, with the
commit they were last green at) and the ones that do not pass. The zef KPI is
unchanged. See ADR-20342's 2026-12-15 amendment.
