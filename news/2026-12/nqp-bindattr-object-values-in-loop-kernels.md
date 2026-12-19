# Loop kernels write `nqp::bindattr` of a number

`nqp::bindattr($obj, C, '$!x', $value)` (the object-valued form) inside a loop
now stays in a loop kernel when the attribute already holds an `Int` or a
`Num` and the value written is a number of the same kind. Before, only the
native `nqp::bindattr_i` / `nqp::bindattr_n` forms were taken, and nqp-heavy
code that keeps counters in untyped attributes left the kernel.

- The write uses the same buffer-then-commit path as `bindattr_i`
  (ADR-9291 Amendment 1, §A1.3): it happens once, at the end of the iteration.
- The kernel looks at the attribute's kind when the loop enters it. An
  attribute holding anything else (a `Str`, `Any`, an object), or a value of
  another kind, keeps the loop on the interpreter, as before.

The `nqp::bindattr` row of the ADR-9291 bench went from 117 ns to 45 ns per
iteration (rakudo: 32 ns).
