# `for` iterates a lazy Seq with a role mixed in

`for` over `(1 ... *).map(...) but R`, including `for self` in a role method,
iterated nothing until something else had reified the Seq. The loop now
unwraps such a mixin and pulls the wrapped Seq lazily, so `last` still stops
an infinite one. A mixin with its own `iterator` keeps using it.

Seq::Bounded's `while`/`until` (`gather for self { ... }`) now answer like
raku (#21107).
