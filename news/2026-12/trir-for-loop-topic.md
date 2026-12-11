# TRIR runs `for` loops with the implicit topic

A routine on the typed IR (TRIR) can now contain `for EXPR { ... }` with the
implicit topic `$_`. Before, the whole routine declined to the bytecode path.
JSON::Fast's `pretty-positional`, `pretty-associative`, `unpretty-positional`
and `unpretty-associative` helpers now run in TRIR (ADR-20992 B.2).

A plain `List` or `Array` is read in place, one element per iteration, as the
bytecode loop reads it. A gather `Seq` and a lazy list are pulled one element
at a time, so their side effects interleave with the body. Anything else is
iterated through its `.iterator`. When the body can observe it, the topic is
the `Array` element's own container, so a callee that binds `$_` sigilless
writes the element. A `List` element stays immutable.

Two more pieces were needed. `.list`, `.cache`, `.key`, `.value` and
`.contains` are admitted as value-only methods (B.4). A boxed operand of an
`nqp::` `_i` form (`nqp::sub_i(..., $spacing)` with a free `int`) is
narrowed with `nqp`'s own `iarg` coercion.
