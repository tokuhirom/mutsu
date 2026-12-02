# Declarator slangs run in the program's own interpreter

A slang that overrides `routine-declarator`, `scope-declarator` or
`package-declarator` used to run on the activation interpreter, a second
interpreter on its own thread. The program then replayed its actions against
the real objects when it ran (ADR-17243). That cost a thread, ran every action
twice, and lost an action's effects whenever the slang's roles were lexical to
its module, because the replay could not name them.

The program's own parse now hosts these slangs in process, as it already did
for the other slang productions (ADR-17558 §7.18). Two pieces make that
possible (ADR-19903):

- A routine's `meta-object` that the action asks for at parse time is the
  method the class installs. The node's stand-in routine is recorded. Lowering
  tags the method declaration with it, and the class body's registration takes
  its `RoutineCell`. Roles the action mixed in, their attributes and the
  method's identity all carry over.
- A package declarator's resolver answers the real package the production
  stands in and `GLOBAL`, so the action binds straight into the unit's
  packages.

A module whose own compile uses such a slang keeps the activation interpreter
and the replay. That compile may be precompiled, and precompilation cannot
carry the minted objects yet. Parse-only paths (`--dump-ast`,
`--dump-bytecode`) still run no slang code, which
`t/tooling/dump-ast-no-execute-routine-declarator.t` pins.
