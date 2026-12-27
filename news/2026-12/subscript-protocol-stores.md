# `$obj<x y> = 7, 8` calls `ASSIGN-KEY` once per key

On an object with its own `AT-KEY` and `ASSIGN-KEY`, a slice assignment stored
the whole list under the joined key `"x y"`. It now stores one value per key.

`$obj<k>++`, `$obj<k> += 1`, `$obj<k> .= succ` and `($obj<k>, $y) = 1, 2` write
into the container that `AT-KEY` answers, as in rakudo, and die when it answers
a bare value. mutsu called `ASSIGN-KEY`, or did nothing. The same holds for
`AT-POS`, whose slices go through it too.
