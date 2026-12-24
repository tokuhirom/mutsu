# The panic-surface check counts per file

`make check-panic-surface` compared one total with a limit, so two pull
requests that each passed could leave the branch red once both were merged. It
now compares each file with its own row in `scripts/panic-surface-baseline.txt`,
as the slow-path check does. A file may not grow, a fall needs no edit, and
`--update` records code that moved to another file as long as the total does
not grow.
