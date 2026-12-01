# A scan skips a failed start's leading run inside a capture group too

An unanchored match tries each start position in turn. For a pattern shaped `X+ tail`, a
start that fails rules out every start inside the run of `X` it consumed. A later start
reaches the same end of the run, so it offers `tail` a subset of the positions the failed
start offered. The engine's scan already skipped those starts, but only when the run was the
program's first op and `tail` held only atoms. `(\w+) '=' (\d+)` and `$<k>=[\w+] '='` open
with ops that mark where the capture starts, and close the group or alias after the run, so
they never got the skip. The scan re-ran `\w+` from every character of every word.

Those ops only record a capture's span: they never fail and they decide nothing about whether
a start matches. A failed start leaves no captures behind. The run may now follow them, and
`tail` may hold them.

`bench-regex-capture` dropped by a further 15.99% in instructions (callgrind, `BENCH_DET=1`,
warm), on top of #19801's 15.89%. No other row moved by more than 0.13%.
