# A plain `my @x = <list>` declaration stores straight into its slot

`my @parts = $line.split(" ")` in a loop body used to run the whole
container-assignment cascade on every iteration. That cascade covers Proxy
fetches, lazy and shaped arrays, typed coercion, `Nil` decay, the
circular-reference fixup and the alias-aware env mirror. Together it cost about
12.5k instructions per declaration.

A fresh, untyped, unshaped `@` lexical assigned a finite list of plain values
now has its own lane (`src/vm/vm_decl_array_lane.rs`). The lane copies the
list into a new, detached Array, stamps the variable name and stores it in
the slot. If the slot is read by name (any `@x.method` call site), the lane
also writes the same env mirror the general store would. Every other shape keeps
the general store, including these:

- a typed or shaped declaration;
- `is default`;
- `Nil` or container elements;
- a self-reference;
- a desugaring temp;
- an env cell left by a reference push.

`benchmarks/bench-string.raku` drops from 85.6M to 80.9M instructions
(-5.5%) under callgrind (#19865).
