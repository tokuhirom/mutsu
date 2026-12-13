# A `my package` declared in a method is reachable by its short name

`class C { method m { my package V { our sub hi { 'hi' } }; V } }` returned the
string `V` instead of the package: the method body is compiled under `C`, so
the package is stored as `C::V`, but its short name was bound only when the
running package was `C`, and a method runs under its caller's package. A
`my package` that spells its own short name now binds it wherever it runs, so
`C.m.WHO.keys` is `(&hi)` and the value can be bound into `GLOBAL` with its
routines reachable by name, as on rakudo (#21335).
