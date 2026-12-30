# Methods that call a block they are given are faster

`method apply(&f, $x) { f($x) }` now runs in the specializing tier, as a sub of
the same shape does: calling a block, a named sub or a multi through a `&f`
parameter no longer needs a full frame for the method around it.
