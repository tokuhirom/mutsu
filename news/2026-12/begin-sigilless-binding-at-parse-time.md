# A `BEGIN` that binds a sigilless name runs at parse time

The parse-time loader refused a `BEGIN` whose body binds a sigilless name of
its own and names it: a `my \x`, a `\a` parameter of a pointy block or loop in
it, or a `\args` parameter of a routine of the unit it calls
(`sub make(Mu \args) { args.elems }`). The name looked like a term of the unit
the analysis did not know ("it names args (Term), which is neither core nor
reachable"), so the `BEGIN` was kept in the BEGIN-time prologue and held back
every later `BEGIN` of the unit.

A term the analysed code binds sigilless itself is now its own, unless the
unit also declares a term of that name. Such a `BEGIN` runs when the parse
reaches it, as on rakudo (ADR-20414, #20166).
