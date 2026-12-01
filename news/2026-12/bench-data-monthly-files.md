# The bench history is one file per month, finished months gzipped

The `bench-data` branch kept each bench series in one ever-growing file at its
root: `bench-det-history.tsv` had reached 44 MB (335k rows) and
`bench-history.tsv` 39 MB (231k rows). Every bench run appended a few kilobytes
and committed the whole file again, about 7,000 times so far, and every
`bench.yml` run, every `pages.yml` deploy and every agent's `git fetch` pulled
the 83 MB tip, mostly July-to-November rows nobody reads.

Each series now has one file per UTC month: `wall/YYYY-MM.tsv`,
`det/YYYY-MM.tsv` and `runners/YYYY-MM.tsv`, each with its own header line.
Only the current month's file is plain and appended to. The first bench run
of a new month gzips every earlier month in a commit of its own, and an
archived month is never rewritten. Converting the data as of 2026-12-01 gives
a tip of about 8 MB:

| | before | after |
| --- | --- | --- |
| tip tree | 83.1 MB (3 files) | 8.0 MB (7.1 MB of archives, 0.9 MB current month) |
| blob a det run rewrites | 44 MB, still growing | the current month: 0.6 MB on Dec 1, about 18 MB by month end |
| blob a wall run rewrites | 39 MB, still growing | the current month: 0.3 MB on Dec 1, 4-6 MB by month end |

The bytes a run adds stay the same (about 11 KB for a det run and 10 KB for a
wall run). What changes is the size of the file that each commit rewrites and
that each shallow fetch downloads.

`scripts/bench-data.py` is now the only reader and writer. `cat wall` (or
`det`, `runners`) joins the months back into one TSV, plain and gzipped alike,
straight from `origin/bench-data` with no checkout. So the bench comparison
step still finds its baseline when the previous run is in last month's
archive, and the trend page is built from the same rows. Rendered from the
converted data, the page is byte-identical to the one rendered from the old
files. `append` writes the current month and `archive` gzips finished months.
`migrate` converts the old root files. bench.yml runs it inside its
re-clone-and-push retry loop, so the conversion lands as an ordinary commit on
the first bench run after this change. It does nothing once the old files are
gone, and it absorbs the rows that a run started on the old workflow appends
to a root file it recreates. The branch's history is not rewritten: the old
files stay in its earlier commits.
