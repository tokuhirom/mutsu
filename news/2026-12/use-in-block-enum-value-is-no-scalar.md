# A block's `use` no longer binds an enum value as a `$` variable

A `use` inside a block bound each value of an exported enum both as a term and as a `$` scalar of the same name, so `$Green` read the enum value `Green` in that block. Only the term is bound now, as in rakudo.
