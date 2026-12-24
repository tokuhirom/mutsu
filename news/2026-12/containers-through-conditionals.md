# Conditionals and symbolic names hand over the variable

- `f($c ?? $a !! $b)`, `my $r := $c ?? $a !! $b`, and `for`/`given`/`with` over
  such a conditional now pass the chosen variable itself, so an `is rw`
  parameter or a store through the alias reaches it. The same holds for
  `$::($name)` and `OUTER::<$x>`.
- Reading `$::($name)` when no variable has that name answers a `Failure` of
  `X::NoSuchSymbol`, and assigning to one throws. Both were silent before.
  Reading a caller's variable that is not dynamic through `$::('CALLER::x')`
  throws `X::Caller::NotDynamic`.
