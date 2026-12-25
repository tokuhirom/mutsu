# List routines take list objects, native arrays and endless lists as rakudo does

An object of a class that `is List`, held in a `$` variable, is now one item to
`X`, `Z`, `list` and the reductions, and `cmp`, `sort`, `max`, `(elem)` and
`(|)` look at the elements it holds:

```raku
class Triple is List { }
my $t = Triple.new(3, 1, 2);
say $t cmp (3, 1, 2);    # Same (was More)
say 3 (elem) $t;         # True (was False)
say list($t).elems;      # 1 (was 3)
```

More list calls that gave another answer than rakudo:

- `max`, `min`, `minmax`, `sum`, `flat`, `map`, `grep`, `first`, `reduce`,
  `produce`, `classify` and `permutations` consume the `Seq` they are given. A
  second call with the same `Seq` dies with `X::Seq::Consumed`.
- `list` and `produce` of an endless list stay lazy, and `sum` and `reverse`
  refuse one. `sum(1..Inf)` is `Inf`; it was a large integer.
- `sort` and `reverse` of a native array give a native array, and `head`,
  `tail`, `unique` and `squish` a `Seq`.
- `splice` inserts the elements of a lone `Range` that is held in a `$`.
- `|@a X @b` and `|@a Z @b` take each element of `@a` as an operand.
