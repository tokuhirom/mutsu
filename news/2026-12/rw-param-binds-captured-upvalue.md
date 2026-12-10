# An rw argument read as an upvalue binds the captured cell without a writeback

ADR-19693 stage 4 continues (#19693). A closure such as
`my $thunk = { increment($i) }` reads its free variable `$i` with
`GetUpvalue`. The variable is passed to a call, and the closure escapes, so the
creating frame already keeps `$i` in a shared cell. The parameter of
`sub increment($out is rw)` found that cell in the caller's env and bound it.

The binder still queued a by-name writeback of `$out` into `i` for the
closure's exit, though. It dropped that writeback only when the argument
arrived as a `VarRef` whose slot proved that the name is not a local of the
calling code. An upvalue read hands over the bare value, with no `VarRef`, and
its call-site descriptor names the variable without a slot. That is ADR-19693
D1's `Captured` source.

The binder now treats a source that has no slot anywhere the same way: neither
the `VarRef` nor the call site's slot map gives one. When the caller's env
already holds the variable's cell, the parameter binds that cell, and nothing
is written back by name.

Measured with a gdb breakpoint inside `apply_rw_bindings_to_env`'s loop:

- `t/routines/signature/closure-rw-param-writeback.t`: the `("out", "i")`
  writebacks fell from 2 to 0;
- the new `t/routines/signature/rw-param-binds-captured-free-var.t`: from 1 to 0.

The new test is checked against rakudo. It covers repeated calls, `is raw` and
sigilless parameters, a write before `die`, type constraints, `.VAR.name`, and
`start` blocks.
