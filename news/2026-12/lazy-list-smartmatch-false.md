# A lazy list in a list smartmatch answers False without being read

A side of a list smartmatch whose `.is-lazy` is true no longer matches, as in
rakudo. Before, a `lazy gather` was read element by element, so
`(lazy gather { take 1; take 2 }) ~~ (1, 2)` answered `True` and an infinite
one hung. The VM no longer reifies a list that carries the explicit `lazy`
marker. The runtime list arm asks `is_lazy_now` instead of treating every
lazy-list value as lazy. A lazy Seq does not match even itself, while an
identical lazy Array still does (#21065).
