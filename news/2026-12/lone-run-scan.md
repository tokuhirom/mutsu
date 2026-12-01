# A scan for a lone greedy run needs no engine entry per match

`.comb(/ \d+ /)`, `.split(/ \s+ /)` and `m:g/ <[a..z]>+ /` scan for a pattern that is one
greedy run and nothing else. The scan entered the regex engine at every admitted start. Each
entry did the run's own work, plus about 400 instructions to set up and tear down a
backtracking loop that had nothing to backtrack into.

A span-only scan now recognises that shape: one `AtomRun` with no upper bound, then `Match`,
with no code and no calls. At each start it runs the atom directly. The greedy run's full
length is the first end the engine would reach, and there is nothing after it that could fail.
If the run is shorter than its minimum, there is no match at that start. The scan also keeps
the run's end for the existing skip of futile starts.

Callgrind Ir, `BENCH_DET=1`, warm: `bench-regex-split-subst` −9.87%,
`bench-regex-long-subject` −8.26%, `bench-regex-global` −4.92%. No other row moved by more
than 0.16%.
