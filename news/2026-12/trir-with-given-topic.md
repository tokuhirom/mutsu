# TRIR runs `with` and `given`, and JSON::Fast's `jsonify` with them

A TRIR routine body now admits the topicalizing statements (ADR-20992 B.1):
`with EXPR { ... } else { ... }`, `given EXPR { ... }`, and the
statement-modifier `STMT given EXPR`. The topic is a read-only slot holding
the decontainerized value, the same mechanism as the `for` loop's topic. The
`with` probe is a new `TrOp::CallDefined`. It shares one routine
(`call_defined_on_stack`) with the VM's `CallDefined` opcode, so a user
`.defined` is dispatched and a `Failure` is marked handled exactly as on the
untyped path. A `given` or `with` over a plain variable still declines,
because there the topic aliases the variable.

A sigilless parameter may now be read for its truth in a ternary or `if`
condition (`obj ?? "true" !! "false"`), and `.Rat`, `.Bridge`, `.DateTime`
and `.^name` join the value-only methods.

With these, JSON::Fast's `jsonify` is accepted into TRIR. On the encode bench
(`to-json` of the META6-shaped document, callgrind on a profiling build, the
per-encode slope between 20 and 80 encodes) the cost went from 3.97M to 3.00M
instructions per encode, -24%.
