# A caller's class no longer changes a coercion type

`sub f(Bool(Mu) $x)` coerces to the `Bool` it was written with. Before, a
`my class Bool` in the scope of the caller took its place, and since `ok` of
`Test` is such a routine, `{ my class Bool { }; ok 1 }` died with "Impossible
coercion from 'Int' into 'Bool'". The same holds for methods, return types,
variables and the program's own classes.
