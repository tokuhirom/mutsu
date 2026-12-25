# Nested subs that write outer variables, and hot routines that contain loops

`Text::CSV`'s `parse` is one long method: nested `my sub`s that write the
method's scalars, around a C-style loop. Two things made that shape slow.

- A nested sub's `$x = ...` and `$x++` on a variable of the routine around it
  went through a lookup by name. They now go to the variable's cell chosen at
  call entry, as its reads already did. A core return type (`--> Bool:D`) that
  the value's tag already admits is no longer resolved on each return.
- One loop, `given`, `~~` or `do` block kept a whole routine out of the JIT.
  The generated code now runs such a statement through one helper call and
  continues after it. `MUTSU_VM_STATS=1` names every op that keeps a routine
  out, not only the first one; for `Text::CSV` that list is now empty. Code around
  such a statement compiles after twenty times the usual number of calls and in
  the fast tier, because it saves less per call than it costs to compile.

A method call also no longer looks its own `my` variables up by name when it
starts, and a loop entry no longer rescans the loop body once a class declares
`DESTROY`.

A condition whose own `Bool` method dies now ends the statement in hot code
too. `$obj ?? 1 !! 2` in a sub called by name used to go on as if the `Bool`
had answered True.
