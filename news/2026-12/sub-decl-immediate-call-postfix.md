# A named sub called on the spot is a term

`sub g() { ... }()` at the start of a statement was only accepted when the
statement ended right after the call. Anything more (`sub g() { ... }() ~= "b"`,
`.say`, `+ 1`, or a statement modifier like `if $c`) was a parse error. The
statement parser now hands such a statement to the expression parser, where
the declaration is a term (#20493).

As a term, the declaration is also installed in the enclosing scope: the
immediate call is the declaration's value called on the spot. Before, the
expression form wrapped the declaration and the call in their own block, so
`say(sub b() { 41 }()); b()` did not see `b`.

Trait::Traced's `t/02-routines.t` uses the assignment form and now compiles.
Writing through the container such a call returns is #20494.
