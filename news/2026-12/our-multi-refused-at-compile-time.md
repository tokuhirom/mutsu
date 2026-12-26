# `our multi sub` without a `proto` is a compile-time error

"Cannot use 'our' with individual multi candidates" came when the declaration
was reached, after the program had already run up to there, and not at all in a
block that never ran. It is now raised before the program starts, as in rakudo.
A unit that imports a module is still judged at run time: the module may export
the `proto`.
