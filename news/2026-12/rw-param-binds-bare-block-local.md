# An rw argument from a bare block's local binds its container

ADR-19693 stage 4 continues (#19693). A local declared in a bare block is
mirrored into the `Env`, because the block's exit restores names from it. So
when such a local was passed to an `is rw`, `is raw` or sigilless parameter
of a pointy block, the binder refused the caller's slot. It took the by-name
route instead: a cell filed under the caller's name, and a writeback at exit.

The binder now checks the record's saved caller env, which is the env every
return path restores. If its innermost tier binds the name to exactly what
the slot holds, the slot is promoted to a shared cell, and that tier's mirror
is replaced with the same cell. This is the shape a closure-captured variable
already has (ADR-0018). The parameter binds the cell, and nothing is written
back by name. A mirror inherited from an enclosing tier, or one out of step
with its slot, keeps the by-name route.

Two redispatch paths still re-resolved the caller's variable by name. With
the mirror now a cell, they read a stale copy:

- A proto's interpreter `{*}` path (taken when a candidate declares a class)
  now rebuilds the candidate's arguments from the proto's current rw
  parameters. The VM path already did this.
- `callsame` no longer copies the caller variable back by name into a
  first-candidate parameter that already holds the caller's cell. The next
  candidate writes that same cell.

Measured with a gdb breakpoint inside `apply_rw_bindings_to_env`'s loop, a
script of three pointy-block calls on bare-block locals (`is raw`, sigilless,
`is rw`) went from 3 non-empty writebacks to 0. Pinned by
`t/routines/signature/rw-param-binds-bare-block-local.t`, checked against
rakudo.
