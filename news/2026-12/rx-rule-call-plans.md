# Grammar rule calls remember their callee

A `<name>` call inside a compiled grammar rule used to look its callee up in a per-thread map
and ask whether the callee needed a binding window on every call. Each call site now keeps a
plan: the resolved callee and whether it needs a window, valid while no rule is defined or
redefined and no rule's captured scope changes. A plan for a proto rule also keeps the proto's
LTM automaton, so a call where none of its candidates can begin with the next character fails
before the call is set up; on Anton's Armenian benchmark that is 95% of the proto calls. Together
with the rule dynvar table now hashed with Fx, the benchmark proxy runs 10.9% fewer
instructions. `MUTSU_RX_CALL_PLAN=off`
turns plans off.
