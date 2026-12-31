# A variable passed to a `\x` parameter no longer takes the slow path

- `f($v, :n)` with `sub f(\h, :$n)`, and `f($v)` from a closure or a loop body
  that closes over `$v`, bind the variable's own container directly instead of
  going through the general binder.
- `**@rest` beside named parameters is bound directly too.
- `sub f(\h) { h = 5 }; sub r($n, &c) { c(); $n }; my $n = 1; r('x', { f($n) })`
  answers `x`: the store no longer reaches the parameter `$n` of the routine
  that calls the block.
