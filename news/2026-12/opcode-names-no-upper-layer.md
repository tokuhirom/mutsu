# The bytecode names no layer above it

`opcode.rs` had one upward reference left (#10779).
`compiled_routine_metadata` decides once, at plan lowering, whether a
routine's `--> spec` names a definite return value or a return type. To do
that it called the compiler's `is_definite_return_spec`, which reads the
parser's type and enum-value registries.

The caller now makes that decision and passes it in, as a parameter. The
callers are the compiler's declaration-plan lowering and the runtime's
forward-declared subs, and both use the new
`Compiler::definite_return_value`. The bytecode only records the answer.
No behaviour changes.

With this, `opcode.rs` leaves the `check-layer-deps` baseline. The bytecode
module names neither the compiler, the runtime, the VM, the builtins nor
TRIR. The baseline drops from 12 upward references in 8 files to 11 in 7.
What is left is the parser's parse-time calls, the promise wake path's
supply ticket and the lazy `Seq`'s map/grep plan slot.
