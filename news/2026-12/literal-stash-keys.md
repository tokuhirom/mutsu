# A stash key with a `::` or a second sigil names its own entry

`Terrain::{q[$x::y]} = 5` stored the value as a variable of a package
`Terrain::x`, so reading the same key back gave nothing and `.keys` listed `x`.
Such a key, and one like `$$`, now names an entry of the stash under exactly
that text for reading, listing, `:exists`, `:delete`, `:=` and `BIND-KEY`.

`CORE::<$_>` reads what `$CORE::_` was set to, wherever that happened, and
`CORE::<$_>:exists` is true.
