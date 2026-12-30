# Subs that call a block they are given are faster

`sub apply(&f, $x) { f($x) }` now runs in the specializing tier: calling a
block, a named sub or a multi through a `&f` parameter no longer needs a full
frame for the sub around it.
