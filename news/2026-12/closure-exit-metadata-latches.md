# A closure call stops paying for metadata families its program never made

A closure's exit carried three kinds of name-keyed metadata back to its caller: a
sigilless binding's alias and readonly markers, a `state` variable's copy-back,
and a whole-env scan for attribute aliases and predictive-`Seq` records. All three
sat behind one process-wide latch, so a single `\x` binding anywhere in a program
(common in module code) made every closure call pay for all of them, including an
O(env) scan of the callee's env.

Each family now has its own latch, and the per-free-variable marker probes ask
the per-name bitsets the store paths already keep before building a key. A
two-variable closure call in a program with a sigilless binding went from 20,710
to 19,887 instructions (-4.0%, callgrind slope); with a `state` variable, from
20,502 to 19,840 (#21149).
