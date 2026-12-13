# An `@`/`%` reached by a BEGIN closure shares its static container as rakudo does

An array or hash that a closure made in a nested `BEGIN` captures now starts
each entry of its scope with its own fresh container, and shares the static
container (the one the closure holds) from its first touch on only once
something has stored into the static container (ADR-21236 amendment 2). This
is when rakudo's per-entry clone starts sharing the static storage. So
`sub f { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; $c(); say @w.raku }`
prints `[][]` on the first call and `[5][5, 5]` on the second, as in rakudo,
where mutsu used to share from the first call. A whole assignment
(`@w = ...`, `@w .= meth`, `($x, @w) = ...`) gives an entry that shares its
own container again, and pushes and element stores keep sharing. A lazy list
stored at BEGIN time is shared without being reified.
