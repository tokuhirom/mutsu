# A `my class` or `my role` is known before its place in the code runs

`my $r = (0 && my role R { method m { 5 } }); R.m` died because the right side
of the `&&` never ran, and so did a sub called ahead of the `my class` it uses:
`my $x = g(); my class C { method m { 4 } }; sub g { C.new.m }`. Such types are
now declared when their scope is entered, as in Rakudo.

Also from the same comparison with rakudo's own tests:

- `Hash.^parameterize(Int, (Str, Int))` and `Hash[Int, (Str, Int)]` keep the
  list of key types, so `my Int %h{Str;Int}` is of that type.
- What the argument of `is default(...)` or `is required(...)` dies of is
  reported as it is and at the name of the attribute, no longer as "An exception
  X::AdHoc+{X::Comp} occurred while evaluating a BEGIN".
- `class Name is RakuAST::Name` inherits from the core type also where `Name`
  already means the class or another type.
