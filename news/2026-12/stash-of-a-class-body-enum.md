# `E::.keys` inside the class that declares `enum E`

A method, a nested class or the body of `class C { my enum E <a b> }` now reads
the stash of its own `E` as `E::.keys`, `E::.elems` and `E::<a>`. It was empty,
or that of an `E` declared around the class (#25457).

`.min(:p)`, `.max(:k)` and the like answer only the first item when a later one
is, or is compared with, a junction, as Rakudo does. A Pair whose `Str` key has
a role mixed in renders as `:k(1)` in `.raku`.
