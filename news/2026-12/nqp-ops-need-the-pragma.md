# An `nqp::` op without `use nqp` is a compile-time error

`say nqp::add_i(1, 2)` ran in a program that does not say `use nqp`. It is now
refused before anything runs, as rakudo does: "Could not find nqp::add_i, did
you forget 'use nqp;' ?" (`X::NQP::NotFound`). `use MONKEY-GUTS` and
`use MONKEY` allow the ops too. The pragma is lexical, `no nqp` ends it, and an
`EVAL` needs its own.
