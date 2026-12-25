# The traits of an enum, and type traits that run once in source order

`enum A is foo <a b>` now hands `A` to the program's `trait_mod:<is>`. Before,
the parser threw the trait away, so the handler never ran and a misspelt trait
passed unnoticed. An unknown name is now an error (`'A' cannot inherit from
'nosuch' because it is unknown.`), and so is a type (`Base type has already been
set for A`). The trait is also in the declaration's `.AST`.

The traits of a `subset` or an `enum` run once per declaration, with their
arguments, as those of a class do. In a loop they used to run on every pass. A
method that a trait adds to a class declared in a block is no longer lost when
the block runs.

A `class`, `role`, `subset` or `enum` with a trait in a block now runs it before
the `BEGIN`s written after the declaration. Such a `BEGIN` used to run first.
(#23411)
