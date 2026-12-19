# `nqp::while` loops run as native loops

A sunk `nqp::while` / `nqp::until` used to compile to a plain jump loop that
no loop kernel or TRIR routine could take. Each iteration ran in the
interpreter, and each native-int op (`nqp::islt_i`, `nqp::add_i`, ...) was a
generic `nqp::` call. An empty counting loop cost 3,486 instructions per
iteration, against 9 for the same Raku `while`.

This is stage N1 of ADR-9291:

- **Loops.** Such a loop now compiles to the `while` statement, so loop kernels
  and TRIR take it. Its body is in statement form: `nqp::stmts` operands become
  statements, a parenthesized `$x = e` becomes an assignment statement, and a
  sunk `nqp::if` / `nqp::unless` becomes an `if` statement.
- **Native-int ops.** `add_i`, `sub_i`, `mul_i`, `bitand_i`, `bitor_i` and
  `bitxor_i`, applied to signed native-int variables or small literals, compile
  to the Raku infix, which wraps the same way.
- **Comparisons.** The native-int comparisons compile to the Raku infix
  wherever only their truth is used.

The empty loop now costs 14 instructions per iteration. A loop that declares a
`my` in its operands keeps the old form, since the declaration belongs to the
enclosing scope. `MUTSU_NQP_WHILE_LOOP=off` and `MUTSU_NQP_TYPED_OPS=off` turn
the two parts off.

The new benchmark `bench-nqp-hot-paths.raku` tracks this kind of module code.
