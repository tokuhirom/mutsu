# Passing a block or a sub to a method is cheaper

`$o.m($x, { ... })`, `$o.m(&f)` and `$o.m($x, f => { ... })` were bound by the
general argument binder on every call. They take the fast method call now.
