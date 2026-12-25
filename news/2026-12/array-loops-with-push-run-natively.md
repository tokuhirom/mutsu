# Loops over an array that push, store or call a sub run natively

`for @a -> $x { @r.push($x) }`, `for @a -> $x { @d[$x] = ... }` and `for @a -> $x { $s += f($x) }` now run as native loops. One such statement anywhere in the body, even in a branch that is almost never taken, used to keep the whole loop on the slow path. A loop that changes the array it runs over stays there, because it has to see the change (#24032).
