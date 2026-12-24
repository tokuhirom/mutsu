# Constants, repeated `my` and `is T` variables follow Rakudo (#23529)

- `if 0 { constant Z = 5 }; say Z` prints 5: a constant with an initializer the
  compiler can evaluate is set even when its block never runs.
- Two `my $x` in one scope are one variable, so a closure made between them sees
  the second value.
- `my $x is T` gives the variable an object of the class or role `T`.
- An unknown variable trait is reported as rakudo does (`Can't use unknown
  trait 'is' -> 'foo' in variable declaration.`).
- `.^mro` of a subset lists the types it refines, and an enum type is a `Cool`
  and an `Int` or `Str`: `Order ~~ Cool` is `True`.
- `my subset :: of Int where ...` without a name parses.
