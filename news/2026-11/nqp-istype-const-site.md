# `nqp::istype` with a constant type remembers its answer per site

A type dispatcher written in nqp asks a chain of `nqp::istype($_, Type)` of
every value it sees, each against a type object the compiler already folded
to a constant: JSON::Fast's `jsonify` runs up to fifteen per value it writes.
Every check re-derived the same answer through the `NqpOp` arm and the
type-check memo, ~360 instructions for what is, for a built-in scalar or a
plain container, one bit per receiver kind and type.

Such a site now compiles to `OpCode::NqpIsTypeC`, which carries the type
object and keeps a copy of the memo's answer per built-in receiver kind (four
ways). A copy is taken only when the memo holds that very key with that
answer, and is valid for the same registry write generation, so whatever
retires the memo entry retires the copy. Instances, type objects, `Proxy`
and `VarRef` operands and computed type operands take the general op as
before.

On `bench-json-fast-encode` this is 548.1M → 528.5M instructions on the JIT
row (−3.6%), 546.5M → 524.5M without the JIT (−4.0%).
