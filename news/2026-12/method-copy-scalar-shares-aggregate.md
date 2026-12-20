# A method's `$x is copy` parameter keeps the argument's Array

`method m(:$k is copy) { $k.push(9) }` called with an Array copied the Array,
so the push never reached the caller. In rakudo a `$` copy is a fresh Scalar
holding the same Array (or Hash); only an `@`/`%` copy owns a new aggregate.
Both of the method binder's fast paths (named and positional) now do the
same, as subs already did (#22954).
