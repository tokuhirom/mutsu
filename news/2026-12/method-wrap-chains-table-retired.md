# Method wrap chains no longer live in a registry table

ADR-21055 M1, slices 2 and 3. Slice 1 moved a user method candidate's
`.wrap` chain onto its declaration's `RoutineCell`. The two chains that have no
declaration to hold them now live on cells too: a multi method's dispatcher
chain and a built-in class's method chain (`$*OUT.^find_method('print').wrap`)
each sit on a cell of their `(owner, name)` method entry. So
`Registry::method_wrap_chains`, the `(class, method, candidate)`-keyed table
every method wrap used to go through, is gone. The registry keeps only the
sets of names ever wrapped, as the fast-path guard a program that wraps nothing
pays one load for.

Slice 2's sources of a `Method` object (`.^methods`, `.^method_table`,
`.candidates`, accessors, `.^add_method`, `augment`) already build their
objects through the one path slice 1 gave the cell, so they needed no change;
`t/oo/method/method-wrap-method-object-sources.t` now pins that each of them
addresses the method's one chain.
