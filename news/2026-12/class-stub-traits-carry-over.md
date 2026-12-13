# A class stub's `is` and `does` carry over to the declaration that completes it

`class C does R { ... }` followed later by `class C { }` composes `R` into
`C`, and `class C is P { ... }` makes `C` inherit from `P`, as in rakudo,
which applies a stub's traits to the type object and composes them with the
full body. mutsu dropped the stub's traits, and when the role was itself
still a stub (`role R { ... }` first) the stub class died with "No matching
candidate found for the parametric role". ScaleVec::Network declares its
classes and roles this way, so it did not load (#21790).

A stub now records its `is`/`does` names, leaves a role that is still a stub
for later, and the completing declaration takes the names it does not repeat
in front of its own.
