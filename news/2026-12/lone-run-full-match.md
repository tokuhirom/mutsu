# A full match of a lone greedy run skips the engine too

`"hello world 42 foo" ~~ /\d+/` matches a pattern that is one greedy run and nothing else.
A scan that wants only spans (`.comb`, `.split`) already answered each start by running the
atom directly (see `lone-run-scan.md`). A match that builds a Match object (`~~`, `.match`,
`.subst`) still entered the engine at each admitted start, paying for its prologue, its
register file and its backtracking loop for a run that cannot backtrack into anything.

Such a program has no capture op and no call, so the captures a full match reports are the
empty pattern level the engine resets at that start. The scan now resets that level and runs
the atom, for full matches as well.

Callgrind Ir, `BENCH_DET=1`, warm: `bench-regex-split-subst` −2.53%, `bench-string` −1.64%,
`bench-regex-global` −1.12%. No other row moved by more than 0.20%.
