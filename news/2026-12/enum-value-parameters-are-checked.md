# An enum value as a parameter is checked in every kind of routine

`sub f(a) { }`, `-> a { }` and `sub (E::a) { }`, where `a` is an enum value,
accepted any argument; only a `multi` and a method checked it. They now refuse
another value with Rakudo's text, and `.signature` writes the value (`(E::a)`).

`.gist` and `.raku` of a value with a string mixed in (`True but "foo"`) are the
string only where the type's own method calls `.Str`, as for a number. A list, a
Bool, an enum value or an object keeps its own form (#23994).

An enum that declares a key twice (`enum H <s t s>`) poisons the bare key, and
`enum E «:!a b»` gives `a` the value `False`.
