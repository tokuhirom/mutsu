# Storing a `Seq` into an array or a hash consumes it

`my @a = s`, `%h = $s`, `my ($a, $b) = s`, a slice assignment, `[s]`, `Array.new(s)`, `@a.append(s)` and `A.new(a => s)` for an `@`/`%` attribute iterate the `Seq`, so a later read of it now dies with `X::Seq::Consumed`, as in Rakudo. The `Seq` used to stay readable. A `Seq` that was cached or read before the store, and one stored as an element (`my @a = s, 5`), are still readable afterwards (#23081).
