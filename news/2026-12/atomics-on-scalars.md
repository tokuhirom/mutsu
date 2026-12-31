# Atomic operations on variables are faster

`cas`, `⚛=`, `⚛+=`, `⚛++`, `⚛--` and `⚛$v` on a variable write its container
directly.

An `atomicint` that passes its largest value wraps around, as in Rakudo, instead
of becoming a big integer. `cas` no longer takes `5e0` for `5`.

After `$x := @l[0]`, an atomic operation on `$x` changes the element, too.
