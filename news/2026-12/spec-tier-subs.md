# Subs and multi candidates run in the specializing tier

A `sub` (or the winning candidate of a `multi`) that takes the light call path is now compiled for the
argument kinds it sees, as a method body already was (ADR-23196 C1). The compiled body runs without a
frame; when it meets something it does not handle, the ordinary light frame continues from that point.
`/`, `div`, `**` and Rat `+ - *` are compiled too.

Such a body also calls other subs by name, calls `max`, `min`, `abs`, `sqrt` and a few more built-ins on
plain numbers directly, runs `while` and `until` loops, and compares Rats. A purely numeric loop of 128 or
more iterations is left to the loop kernels, which run it natively; compiled method bodies used to run such
a loop themselves, up to 10 times slower.
