# Elements that do not exist yet are made through parameters and bindings

`sub f($t is rw, @p, $v) { @p ?? f($t{@p[0]}, @p[1..*], $v) !! ($t = $v) }`
builds a nested structure from the bottom of the recursion, as in Rakudo; it
used to die with "expects a writable container", and with `is raw` it damaged
the caller's hash. A variable bound to a missing element
(`my $x := %h<a>`) now takes `$x<b>.push(1)`, and every other variable bound
below it stays connected to the same structure.

The parts of a sub-signature bind the elements' containers when they say so:
`sub swap([$a is rw, $b is rw]) { ($a, $b) = ($b, $a) }` changes the caller's
array.

`Array[Int]()` and `Hash[Int]()` build a container of their own from an untyped
one instead of changing it, accept hashes, lists of pairs, ranges and single
values, and `Hash(%h)` answers `%h` itself.
