TRIR now preserves the element type of a fresh typed array declaration. Its
`NewTypedArray` operation attaches the same container metadata as the bytecode
VM, so `nqp::push_s`, `nqp::push_i`, and `nqp::push_n` accept matching native
arrays in TRIR-eligible routines instead of seeing an untyped `Array`.

Regression coverage: `t/types/nqp-push-typed-array-trir.t`.
