# Subs and multi candidates run in the specializing tier

A `sub` (or the winning candidate of a `multi`) that takes the light call path is now compiled for the
argument kinds it sees, as a method body already was (ADR-23196 C1). The compiled body runs without a
frame; when it meets something it does not handle, the ordinary light frame continues from that point.
`/`, `div`, `**` and Rat `+ - *` are compiled too.
