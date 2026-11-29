# A `my $x = ...` declaration goes straight to its lean store

A `my $x = <expr>` in a loop body runs two ops per iteration, `SetVarDynamic`
and `SetLocalDecl`, and on bench-class they cost about 1,110 instructions per
declaration, roughly 11% of a workload. The store reached the env-free
declaration lane (#12151) only through `exec_set_local_op`, after the
plain-store attempt, the mainline-capture and hoisted-cell checks and the two
attribute lanes. Every one of those is inert for a declaration in a
non-attribute slot.

`SetLocalDecl`'s interpreter arm and its JIT shim now share
`exec_set_local_decl_op`. It sets the declaration marks and asks the lane
first. A decline consumes nothing, so the general store runs as before.

Three probes that every declaration paid also got cheaper:

- `SetVarDynamic`'s env-free path skips its env lookup for a stale cell when
  the name was never an env key (`maybe_env_key`).
- An untyped declaration's constraint clear returns inline while the program
  has no typed lexical at all.
- `Value::is_bound_slice`, which every scalar store asks of the slot it
  overwrites, keeps its two tag probes inline. Before, the recursion through
  a container cell kept the whole function out of line.

Two declarations in a JIT loop body went from 3,145 to 2,764 instructions per
iteration. bench-class went from 96.59M to 94.48M instructions per warm
workload (-2.2%, callgrind, same-session A/B on a profiling build).
