# The bytecode's site payloads are defined below it

Three opcode payloads named the subsystem that runs them, which made three
upward edges from `opcode.rs` (#10779):

- `OpCode::NqpAttrC`'s `NqpAttrCSite` named `runtime::nqp_attr`;
- `OpCode::NqpCreateC`'s `ClassOperandSite` named `trir::class_operand`;
- `CompiledCode`'s inline-handler `CodeSnapshot` named `vm::vm_handler_snapshot`.

Their data definitions move to a new leaf module, `opcode_sites`. That covers
the attribute-op site types, the class-operand memo and the code snapshot,
together with their pure helpers. The code that runs a site stays where it
was, as `impl` blocks in its own subsystem, which re-exports the types its
callers use.

The `check-layer-deps` baseline drops from 22 upward references to 19.
