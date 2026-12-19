# Grammar rule calls remember their callee

A `<name>` call inside a compiled grammar rule used to look its callee up in a per-thread map
and ask whether the callee needed a binding window on every call. Each call site now keeps a
plan: the resolved callee and whether it needs a window, valid while no rule is defined or
redefined and no rule's captured scope changes. On Anton's Armenian benchmark proxy this, with
the rule dynvar table now hashed with Fx, saves 3.7% of instructions. `MUTSU_RX_CALL_PLAN=off`
turns plans off.
