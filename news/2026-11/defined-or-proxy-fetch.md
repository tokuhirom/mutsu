# `//` tests a Proxy through its FETCH

`//` asked whether a `Proxy` operand itself was defined, which it always is. So
`lv() // 'default'` returned the Proxy even when its FETCH gave a type object,
and so did a NULL slot of a `CArray[Str]`, which reads through a Proxy.

The `JumpIfNotNil` condition now FETCHes a Proxy operand and tests the result.
The operand stays on the stack unchanged, so `//` still returns its left side
as is, container included, as rakudo does (`(lv() // 5).VAR` is a `Proxy`). A
FETCH can throw, so the JIT's condition shim for this opcode now returns a
status: a new `JIT_STATUS_TAKEN` for a taken branch, `JIT_STATUS_OK` to fall
through, or the error status the compiled function returns (#19611). This
completes #19610, which fixed the same gap for `with`, `without` and `andthen`.
