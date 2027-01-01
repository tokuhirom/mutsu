# `$_` of a `.map` block given to a `\x` or `is raw` parameter

`@a.map({ g($_) })` and `@a.map({ $obj.m($_) })` bind a raw parameter of `g`
or `m` without the general parameter binder, which made such a call several
times slower than the same call in a `for` loop.

The parameter is now always the array's element. Before, a method storing into
it, or a sub storing through an alias (`my $y := x`), left some or all elements
unchanged, and a sub could store a value of the wrong type into a typed array.
