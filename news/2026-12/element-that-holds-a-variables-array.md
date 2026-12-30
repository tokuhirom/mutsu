# A store through an element no longer overwrites the Array assigned to it

After `@b[0] = @a`, a store to the element under another name replaced the
whole of `@a`: `for @b { $_ = 7 }`, `given @b[0] { ... }`, `my $q := @b[0];
$q = 7`, `@b.map({ $_ = 7 })`, `@b>>.=elems`, and `f(@b[0])` or `f(%h<x>)` with
an `is rw` or `\x` parameter all did so. They now write the element alone, as
in Rakudo; `.push` and element stores through the element still change `@a`.

A name bound to an element (`my $q := @b[0]`) also stays bound when an Array is
assigned to the element afterwards.
