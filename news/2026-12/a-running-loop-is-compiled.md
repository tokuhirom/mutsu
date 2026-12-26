# A long loop is specialized while it runs

A `while`, `until` or `loop` that has run 256 iterations now goes on in a
specialized body (ADR-24087), also in a routine that is called only once or in
the mainline of a script. Before, only a routine that was called often got one.
When the body meets something it does not handle, the ordinary loop takes over
with the same variables and may switch again later.

A loop that scans a string character by character takes 825 ns an iteration
instead of 1,449 (rakudo: 429). `MUTSU_SPEC_TIER=off` turns it off.

While the profiler is on, no specialized body runs: `--profile` counted only
the first 200 calls of a hot routine.
