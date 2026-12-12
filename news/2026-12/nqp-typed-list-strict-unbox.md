# `nqp::push_i` / `push_n` unbox their operand strictly

`nqp::push_i`, `push_n`, `unshift_i`, `unshift_n`, `bindpos_i` and
`bindpos_n` coerced any operand: a class instance or a type object became `0`,
a `Rat` was truncated, a boxed `Str` was parsed, and `push_i(@a, True)` stored
`0` (#21124). They now unbox as MoarVM does: an `int` slot takes an `Int` (a
`Bool`, an enum value or an `is Int` subclass instance included), a `num` slot
a `Num`, and anything else is refused with MoarVM's own messages ("This type
cannot unbox to a native integer: P6opaque, P", "Cannot unbox a type object
(P) to int.", "Cannot unbox 71 bit wide bigint into native integer").

What NQP converts at the call site is converted at the call site: a native
register of the other kind (`coerce_in` / `coerce_ni`), a native `str` and a
string literal (`coerce_si` / `numify`), an integer literal for a `num` slot,
and an `nqp::` op answering a native. The bytecode compiler
(`src/compiler/nqp_native_operand.rs`) and TRIR
(`src/trir/compile/nqp_native_operand.rs`) emit the same conversions from one
table in `src/nqp_op_ids.rs`, and a native `num` for a `push_s` operand is now
stringified in both tiers too.
