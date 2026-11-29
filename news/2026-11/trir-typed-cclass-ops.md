# TRIR runs `nqp::findcclass`, `findnotcclass` and `iscclass` as typed ops

JSON::Fast asks `nqp::findnotcclass(nqp::const::CCLASS_WORD, $text, $pos, ...)` for every
string it decodes (is it all word characters?) and up to three more per number, and
`nqp::iscclass(CCLASS_NUMERIC, ...)` for every value that is not a string, array or object.
TRIR had no typed form for them, so each call boxed its three integer operands, went through
the generic `nqp::` dispatch (argument vector, REPR check, a name-keyed table walk) and unboxed
the answer again.

They now have typed TRIR ops (`FindCClassS`, `IsCClassS`) that take the class, offset and count
off the native bank. Both they and the `nqp::` table call the one body in `builtins::cclass`
(`nqp_find_cclass`, `nqp_iscclass`).

Writing the test against rakudo turned up a wrong answer in that body. `findcclass` and
`findnotcclass` clamped a negative offset to 0 and ignored a negative count, so
`nqp::findcclass(CCLASS_NUMERIC, 'abc', -3, 2)` answered 2. MoarVM answers -1. Its rule is
that the window's end is `offset + count` cut down to the length, and a start outside the
string, or a window ending before it starts, scans nothing and answers that end.
`str_prim::find_char` now follows it.

`bench-json-fast-decode` (+jit, callgrind, one workload): 1,197,590,212 → 1,161,075,783
instructions (-3.0%). `t/vm/codegen/adr0112-trir-cclass-ops.t` pins the ops against the untyped
path and rakudo.
