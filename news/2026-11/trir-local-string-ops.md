# TRIR string ops read their string slot and needle in place

TRIR's stack forms of `nqp::eqat`, `nqp::index`, `nqp::substr` and
`nqp::findcclass` take the string and the needle off the boxed bank. A scanner
writes them as `nqp::eqat($text, '"', $pos)`, so each call cloned the `$text`
slot and the `'"'` constant onto the bank (an atomic refcount pair each), only
for the op to read through them and drop them.

When the string operand is a plain `str` slot the body never reassigns, and
the needle is a string literal, TRIR now emits operand-direct forms:
`EqAtLocalC`, `IndexLocalC`, `SubstrLocal` and `FindCClassLocal`. Only the int
operands go through the bank. The `OrdAtLocal` family is the precedent. An int
operand that rebinds the slot makes the routine decline, as for those ops.
When a callee is inlined, its needle constants are renumbered into the
caller's constant table.

On `bench-json-fast-decode` (callgrind, `BENCH_DET=1`), `payload_op` falls by
30% and the run goes from 880.2M to 840.2M instructions (-4.5%). Refs #8673.
