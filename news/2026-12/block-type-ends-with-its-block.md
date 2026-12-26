# A `my` type of a block is unknown after the block at compile time

`{ my subset P of Int }; say P` printed `(P)`, and after a `my class` of a
routine or a loop body the bare name printed `P`. Both are now refused when the
program is compiled, as in rakudo; a `my class` of a plain block used to be
refused only when that line ran
([#24254](https://github.com/tokuhirom/mutsu/issues/24254)).
