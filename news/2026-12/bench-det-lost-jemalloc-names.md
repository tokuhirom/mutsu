# The bench CI no longer records a broken allocation count

About one benchmark CI run in 170 recorded only glibc's ~100 allocations
for every benchmark, because the profile had lost the names of jemalloc's
entry points; the next run then warned of an allocation regression on every
row. `scripts/bench-det.sh` now notices a jemalloc build whose profile has no
`_rjem_*` call, records `NA` for that run's allocations (so the next run
compares against the last good one), and prints valgrind's output and the
count of unresolved function names to the job log (#22970).
