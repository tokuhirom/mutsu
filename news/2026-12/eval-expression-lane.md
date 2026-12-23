# A string `EVAL` of an expression runs without the unit preparation

`"3e0-4e0/5e0**6!".EVAL` holds only numbers, operators and parentheses, so it
can declare, import and refer to nothing. Such an `EVAL` now takes a short
route (ADR-23291): the same parser, compiler and VM, without the snapshots,
declaration checks, prologue passes and RakuAST round trip that every other
unit needs. What a program can see is unchanged: the frames around a user
operator, the `EVAL_<N>` names, exceptions and their backtraces. `Str.AST`,
`.DEPARSE` and `$*CU` never took this route and still give rakudo's trees.
Debug builds build the tree and use a fresh compiler too, and assert that both
give the same unit.

A statement that starts with a digit is now parsed as an expression first, in
every program.
