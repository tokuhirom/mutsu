# A loop that calls a sub runs as fast on a worker thread as on the main thread

A counted loop that calls a unit sub, `for ^3_000_000 { $s = inc($s) }`,
took 0.015 s on the main thread and about 0.9 s from `start` or
`Thread.start`.

A `start` block's body runs with no compilation unit's sub table, so its calls
reach unit subs through bodies compiled on the fly. The loop kernel looks up
each callee before it takes the loop over, and that lookup accepted only the
unit table's bodies. On a worker the loop therefore declined its kernel, and
every iteration went through the generic call path.

The lookup now also accepts the compiled-on-the-fly body that the generic call
would dispatch to. The loop kernel then runs on every thread. #19919.
