# `add_dispatchee` on a block's `multi` from a top-level routine

A top-level routine that adds a candidate to the `multi` family of a block
(`sub push-multi($t, $r) { $t.add_dispatchee($r) }`, called with the block's
`&foo`) lost one of the candidates when another scope of the program had a
family of the same name: the new one took the place of a block candidate that
is hidden while the routine runs. CompUnit::Util's `push-multi` hit this
(#23079).
