# TRIR's instruction set is defined below the bytecode

A `CompiledFunction` carries its TRIR chunk, and a `CompiledCode` carries
its `CallTrir` sites. So `opcode.rs` named `trir::TrChunk` and
`trir::TrCallSite`: two upward edges into the subsystem that compiles and
runs them (#10779).

TRIR's data model moves to a new leaf module, `trir_ir`:

- the chunk layout: `TrChunk`, its parameters, outers, call and method
  sites, inline regions and return check;
- the instruction set, `TrOp`, with `TrCmp`;
- `TrLink`;
- the forward-link cell `TrForward`.

`TrOp`'s attribute-op and class-operand payloads now name `opcode_sites`
directly. The code that compiles, links, runs and observes these types
stays in `trir`, which re-exports them. That includes `TrLink::to`, and
`TrForward::observe`, which records a forward link once the first call has
reached the proved callee. No behaviour changes.

`opcode.rs` drops from 3 upward references to 1, and the `check-layer-deps`
baseline from 14 to 12.
