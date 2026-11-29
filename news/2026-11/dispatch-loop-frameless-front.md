# The bytecode dispatcher stops paying a frame for thin opcodes

Every interpreted instruction went through `exec_one_dispatch`, a function
that inlines most of the opcode groups and so carries a large frame: six
callee-saved pushes and pops, a frame adjustment and argument shuffles on
every op, plus two `OnceLock` probes (the `MUTSU_TRACE=vm` line and the
`MUTSU_VM_STATS` histogram) and, in the call fast paths' loops, an 80-byte
copy of the op's `Result` before its discriminant was even tested.

`bench-json-fast-encode` runs about 300k ops per workload in the interpreter,
most of them thin -- `GetGlobal`, `JumpIfFalse`, `GetLexFree`, `NqpIsTypeC`,
`SinkPopCall`, `LoadConst`, `GetLocal`, `Jump` -- whose whole arm is one call
to an out-of-line handler. The dispatcher now:

- gates both per-op diagnostics behind one relaxed byte, and takes an
  out-of-line copy when either is on, so the fast path calls nothing;
- answers the thin opcodes in a frameless front (`src/vm/vm_exec_front.rs`)
  as tail calls to their handlers, entering the full dispatcher only for the
  rest (the router generator reads the front, so each opcode still has
  exactly one arm);
- returns a fresh `Ok(())` from `exec_one_backedge_polled` instead of moving
  the `Result` through;
- sinks a payload-free word or a built-in scalar (`Int`, `Num`, `Str`,
  `Bool`, `Rat`, `FatRat`, `Complex`) without the full sink's probes -- the
  common case of a sunk string-building call. The full sink moved to
  `src/vm/vm_sink_pop_op.rs`.

Callgrind, per workload ((NW=2 - NW=0) / 2, warm, profiling build):
`bench-json-fast-encode` 335.9M → 317.0M instructions (-5.6%), with
`exec_one_dispatch`'s self cost (front plus full dispatcher) 27.1M → 14.8M. `bench-class`, which already
runs almost entirely in JIT code, is unchanged (145.6M → 145.4M).
