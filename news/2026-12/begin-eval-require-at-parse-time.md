# A BEGIN that EVALs or requires runs at parse time against the unit pad

A top-level `BEGIN` of the program whose body reaches names only at run time
-- an `EVAL` of source text, a `require`, a symbolic lookup -- ran at parse
time only while the unit had declared nothing. Once the unit declared a
variable or a routine, such a `BEGIN` waited for the BEGIN-time prologue, and
every compile-time effect after it waited too (ADR-17558 §7.1).

Under ADR-20414 A2 it now runs when the parser reaches it, as on rakudo, as
long as the unit pad models everything the unit declared so far: plain
variables are pad containers, plain routines are installed by the loader,
packages are composed by the parse, and the stub package of a statically
named top-level `require` is bound for the run. The `EVAL`'s text compiles
against that pad, so a name the unit declares after the `BEGIN` is undeclared,
as on rakudo; a `require` loads through the same interpreter at parse time.

```raku
my $x = 5;
sub f { 7 }
BEGIN say EVAL q[$x];                    # (Any)
BEGIN say EVAL q[f()];                   # 7
BEGIN say (try require Zzz::Nope) // 0;  # 0
```

`roast/S11-modules/require.t` no longer keeps a `BEGIN` in the prologue.
