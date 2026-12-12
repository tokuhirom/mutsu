# Rat/FatRat/Complex in the core scalar check; allocation-free named-key matching

The core scalar type check, which answers a built-in value against one of its
own core types without the general matcher, now covers `Rat`, `FatRat` and
`Complex` too: a `Rat` argument against `Numeric:D` or `Real:D` (the shape
Math::Splines' `b-spline-basis` passes on every call) no longer resolves the
constraint through the role tables. On a positional-to-named multi redispatch
loop this took type matching from 237M to 20M instructions.

Multi-dispatch candidate matching and argument binding also stopped building a
`Vec<String>` of a named parameter's external keys for every argument they
test: `ParamDef::answers_named_key` and the new `nested_named_alias_has_key`
answer the same question without allocating.
