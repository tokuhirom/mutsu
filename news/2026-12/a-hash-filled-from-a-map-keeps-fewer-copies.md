# Filling a hash from a `.map` makes no container per Pair

`%h = @l.map({ $_[0] => $_ })` copies the value out of each Pair and drops the Pair, so
the container each Pair took its value in was made, tracked by the garbage collector and
freed for nothing. When a hash assignment is the only reader of the map, the block now
hands the value over directly. Any assignment of a deferred `.map` or `.grep` to a hash or
an array also stopped copying the whole result once on the way (#23857).

Three more copies are gone. The value a `.map` or `.grep` block returns is moved out of
the block's stack, a Seq that only the assignment holds gives its elements away, and the
hash is built from them directly. Each copy, dropped while the original was alive, had
registered every Pair of the result with the cycle collector: filling a hash of 10,000
Pairs four times registered 50,028 values and now registers 10,032.
