# The bytecode stops calling up for three things it can compute itself

`opcode.rs` builds its per-routine facts and its constant pool without the
runtime. Before this change it reached up for three of them, and each call
was an upward edge #10779 removes:

- **Sigilless alias and readonly keys.** It called `runtime`'s wrappers
  around `MetaNs::SigillessAlias` / `SigillessReadonly`. It now names
  `MetaNs` directly.
- **Constant-pool counters.** The `MUTSU_VM_STATS` counters bumped by
  `CompiledCode::add_constant` move into a leaf module,
  `const_pool_stats`, as the lazy-`Match` counters did. `vm_stats::dump`
  reads them through a snapshot.
- **Routine-body scans.** `routine_scans` asks whether a body uses
  `return-rw`, has a non-`Nil` return, declares a type at its top level or
  declares `state`. It moves from `compiler/` to a leaf module, and the
  bytecode calls it instead of the `Interpreter` wrappers. It is a pure
  `ast_visit` analysis.

`opcode.rs` drops from 22 upward references to 11, and the `check-layer-deps`
baseline by eleven more references.
