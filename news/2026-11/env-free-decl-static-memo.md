# `my` declarations ask their slot's static checks once per chunk

A `my $x = ...` whose slot is its variable's only home writes the slot and
nothing else. The predicate that decides this ran twice per declaration (in
`SetVarDynamic` and in `SetLocalDecl`'s fast store). Most of what it asked is
fixed once the chunk is built: the slot's binding descriptor, its env-sync and
duplicate-name bits, the chunk's `our`/`state` locals and the boxing sets.
That half is now memoized per slot. The process latches and interpreter state
that can change between executions are still asked every time.

A declaration in a loop body that is not JIT-compiled drops from 1,426 to
1,266 instructions, and `bench-class` (10,000 declarations per workload) from
370.24M to 368.31M instructions (−0.5%, callgrind).
