# Native unboxing errors name the operand's real type

`nqp::push_s(@a, P.new)` reported "This type cannot unbox to a native string:
P6opaque, Any" where rakudo says "P6opaque, P" (#21018). The message took the
built-in type name, which answers `Any` for every class instance, `Package` for
a type object and `Int` for an enum value. A new `unbox_debug_name` helper gives
MoarVM's debug name instead: the class of an instance, the enum's own type, and
`Int+{R} mixin` / `P+{R} mixin` for a value with a role mixed in. Every
"cannot unbox to a native ..." message uses it (`push_s`, `bindpos_s`,
`unbox_i`/`_n`/`_u`, the native coercions, native attribute stores, the RakuAST
nodes).

A type object now gets MoarVM's own refusal on `push_s` / `bindpos_s` ("Cannot
unbox a type object (P) to a str."), and `Nil` counts as one for `unbox_s` /
`unbox_i` / `unbox_n` too, which previously returned an empty string or zero.

The lenient coercion of `push_i` / `push_n` / `unbox_i` operands that rakudo
refuses is tracked in #21124.
