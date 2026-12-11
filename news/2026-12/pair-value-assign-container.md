# A Pair built from an assignment holds the assigned container

`key => ($var = v)` and `key => ($ = v)` now hold the assigned Scalar
container, as in rakudo. A write through `$pair.value` reaches the variable,
and `.VAR.^name` is `Scalar`. The anonymous `$` stays one state cell per
expression site, so two calls of `sub f($n) { k => ($ = $n) }` hand back the
same container.

A `given`/`with`/`without` block now starts its own `state` fresh each time
the enclosing block runs, like an `if` branch or a bare block. So
`for 1..3 { with $_ { state $n = 0; print ++$n } }` prints `111`. A statement
modifier keeps its state.

Together these make ArrayHash's `take $k => $=$v` build distinct, writable
pair values. ArrayHash's `t/array-hash.t` and `t/multi-hash.t` drop from 13
and 17 failing subtests to one each; that one is #21067 (#21046).
