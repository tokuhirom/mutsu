# The values of an inner `enum` are computed while the code compiles

An `enum` with computed values in a routine, method, closure or loop body
(`sub f { my enum E (@n) }`) computed them each time its scope ran. They are
computed once now, when the declaration is compiled, as for an enum of the
unit's own level: a variable or parameter has no value yet, which gives the
"No values supplied to enum" worry or an error, and a `BEGIN` behind the
declaration finds the enum with its keys. A nameless `enum (@n)` has its worry
too. Also (#25190):

- a method reads the computed keys of a `my enum` of its class or role;
- `my $a; enum E <$a b>` is a redeclaration of `$a`;
- the worry of an enum in an `EVAL` names `EVAL_0`.
