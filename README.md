# bench-data

Written by `.github/workflows/bench.yml` on `tokuhirom/mutsu`; read it with
`scripts/bench-data.py` (on `main`), which documents the layout:

- `wall/YYYY-MM.tsv` -- wall clock, with the rakudo / rakupp ratios
- `det/YYYY-MM.tsv` -- callgrind instruction + heap allocation counts
- `runners/YYYY-MM.tsv` -- the host CPU of each bench run

One file per UTC month, each with its own header line. Only the current month
is plain `.tsv` and appended to; finished months are `.tsv.gz` and never
rewritten. `docs/benchmarks.md` describes the columns.
