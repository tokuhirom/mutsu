# A `when` with a Bool condition skips the smartmatch

`when $n < 0` evaluates its condition to a Bool, and `Bool.ACCEPTS` answers
that Bool whatever the topic is. mutsu ran the full smartmatch for every such
clause anyway. Now a Bool condition decides the clause directly. The topic is
still read once per clause, as rakudo reads it, so a `Proxy` topic's `FETCH`
still runs.

The `~~` operator answers a Bool matcher the same way. So
`@xs.map({ ... }) ~~ True` no longer runs the map's callbacks, matching rakudo.

On a standalone copy of Math::Sequences' `strict-partitions` (`@A000793[^36]`,
callgrind), the smartmatch's 95M instructions (3.4% of the run) are gone.
`@A000793[^48]` went from 2.40-2.46 s to 2.20-2.31 s. Refs #19680.
