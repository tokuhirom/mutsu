# `nqp::push_s` / `nqp::bindpos_s` stringify a native int or num variable

`nqp::push_s(@a, $n)` with `my int $n = 7` died on the bytecode path with
"This type cannot unbox to a native string: P6opaque, Int", while TRIR compiled
the same call with `IntToStr` and pushed `"7"` (#21017). NQP coerces a native
int or num register to a native str for a `str` operand, so the bytecode
compiler now emits that coercion when the operand is a variable or parameter
declared with a native int or num type, as it already did for an `nqp::` op
that returns a native int. A boxed `Int` in a plain `Scalar` is still refused,
as on rakudo.

Two gaps in the compiler's per-chunk declared-type map turned up on the way and
are tracked in #21120: an untyped inner redeclaration keeps the outer native
type, and a nested closure does not see a captured variable's native type.
