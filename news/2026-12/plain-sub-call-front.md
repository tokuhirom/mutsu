# A plain sub call skips its probe chain once it has run

A positional call of a sub from code the specializing tier does not compile (the mainline, a
`for` body, a block) used to ask about twenty "is this name special?" questions on every call
before reaching the callee's native kernel or TRIR body: lexical routines, `nqp::` ops, qualified
names, increment operators, unit-private routines, wraps, user infixes and more. Nearly every one
answers the same thing for the same name until the program declares, wraps, imports or EVALs
something.

The ordinary path now records, in the name's direct-mapped dispatch slot, that it ran the call
straight into the kernel or TRIR body with every name-keyed probe answering "nothing special"
(ADR-23021). The next call from any site checks the slot's epoch and a world stamp (the module
visibility, unit-private names and wrap table generations), then the few facts that belong to the
site, the running frame and the arguments, and runs the body directly. Any "no" sends the call
down the ordinary path untouched. Debug builds re-derive the skipped probes on every hit, and
`MUTSU_PLAIN_CALL=off` turns the front off.

`for ^$N -> $i { $acc = f($i, 1) }` with `sub f($a, $b) { $a + $b }`: 1,946 -> 1,492 instructions
per iteration; the call op itself 1,106 -> 643. With a TRIR body (`$a ~ $b`): 4,210 -> 3,701.
