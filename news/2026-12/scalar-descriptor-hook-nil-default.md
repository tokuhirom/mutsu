# A Nil assigned to a hooked Scalar reaches the descriptor's default

A Scalar container with a custom descriptor (ADR-20492, installed by a
variable trait with `nqp::bindattr($var, Scalar, '$!descriptor', ...)`)
runs rakudo's store protocol: a `Nil` becomes `$desc.default`, then
`$desc.assigned` sees the container. The local-assignment path reset the `Nil`
to `Any` (or the declared type object) before it reached that protocol, so
the descriptor's `default` was never asked and `assigned` saw `Any`.

The resets now step aside for a hooked container and leave the `Nil` to the
descriptor (#21330).
