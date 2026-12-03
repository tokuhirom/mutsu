# `Str.AST` runs the string's `CHECK` phasers and returns what they rewrote

The end of the compile that rakudo's `Str.AST` performs runs the string's
`CHECK` phasers, newest first, with `$*CU` bound to the unit's tree. A phaser
that rewrites `$*CU`, for example with `nqp::bindattr` on one of its nodes,
changes the tree `.AST` returns. mutsu returned the parsed tree untouched and
ran each `CHECK` only when the tree was `EVAL`'d (#19127).

Now `Str.AST` runs a top-level `CHECK` at the end of its parse, on the calling
interpreter, in a nested run. It binds `$*CU` to the tree and returns the tree
the phasers left (ADR-18342 D6). The phasers are marked in that tree, so
lowering it does not run them again. A `CHECK` that dies makes `.AST` throw
`X::Comp::BeginTime`.

A `CHECK` that names something the string itself declares, such as one of its
routines, needs the unit that has not run yet. It keeps running when the tree
is `EVAL`'d, once.
