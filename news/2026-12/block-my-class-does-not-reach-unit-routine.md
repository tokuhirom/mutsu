# A block's `my class` no longer reaches a routine written outside it

With `my class K` at the top level and `sub g { K.n }`, a block that
declared its own `my class K` and called `g()` made `g` use the block's
class, and `g` kept using it after the block had ended. A routine now reads
a `my` type of the scope it is written in by that type's own declaration,
as rakudo resolves it lexically (#22076).
