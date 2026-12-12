# `no strict`: a mutating method on an undeclared array or hash keeps its value

Under `no strict`, an undeclared `@x` or `%y` is the package's `our` variable.
An assignment already declared it, but `@x.push(3)`, `@x.append(...)`,
`@x.unshift(...)` and `%y<a>.push(1)` mutated a fresh empty container that
nothing kept, so `@x` read `[]` afterwards. The read of an undeclared array or
hash now auto-declares it, in the env and in the package store, when the scope
is under `no strict` (`Interpreter::no_strict_autovivify`), so the method
mutates the variable (#20717).

The same call in a parse-time `BEGIN` under a unit-level `no strict` is #21249.
