# The list of `do for` holds the containers its body answers

```raku
my @p := do for 1..3 { my $x = $_ };
@p[0] = 9;          # was: "Cannot modify an immutable Int"
say @p;             # (9 2 3)
```

The same holds for `$x` as the last statement, for an element (`do for ^2 { @a[$_] }`
now writes to `@a`), and for `if`, `given`, `when` and nested blocks that end with one
of them, also with a `LEAVE`, `FIRST` or `CATCH` in the body. A loop whose values are
only copied (`my @a = do for ...`) runs as before.
- `.join` of a list that holds the place of a missing element (`(%h<none>, 1)`)
  reads it as undefined, with the warning. It printed `(Any)`.
