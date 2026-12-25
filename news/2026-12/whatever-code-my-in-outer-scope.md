# A `my` in a starred expression declares its variable outside the closure

The variable of `* + (my $x = 5)` belongs to the scope around the expression,
and each call of the closure assigns it. mutsu declared it in the closure, so
the code after the expression read an empty variable.

```raku
my @r = (1, 2).map(* + (my $k = 5));
say $k;     # 5, was (Any)
```

The same goes for typed variables, arrays, hashes, lists of variables, `:=`,
`.=` and `+=`. A `state` variable still belongs to the closure.
