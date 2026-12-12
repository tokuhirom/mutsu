# TRIR binds sigilless locals and reads Pair fields without the general dispatch

A TRIR routine body now admits a sigilless local, `my \x := EXPR`, which is
JSON::Fast's `my \pairs := associative.list`. The declaration binds exactly
the value `EXPR` produced and can never be rebound. So a read-only slot
holding that value is the binding, and a read of it is admitted anywhere,
unlike a sigilless parameter.

`.key` and `.value` of a plain Pair in a TRIR body (`MethodGen`) are now
answered from the built-in Pair row, through the routine the VM's
pair-accessor lane uses (`pair_accessor_by_value`). They used to take the
general method dispatch. That cost so much that, in an experiment with
JSON::Fast's `pretty-associative` admitted into TRIR, the encode got 27%
slower than on the bytecode path (3.82M against 3.00M instructions per
encode). With the shared row it is 5% faster (2.85M). The real module's
`pretty-associative` still declines, because of its `*.key` closure
(ADR-20992 amendment B.6, next).

The precompilation cache format moves to 86 for B.1's `TrOp::CallDefined`.
