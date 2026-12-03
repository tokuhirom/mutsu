# Binding a lazy list to an `@` variable keeps the list

ADR-19760 S3b. `my @s := (1, 2 ... *).list` used to tag the bound list with
array context, so it reported `Array` and rendered `[...]`. Rakudo binds the
list it is given: a `List` that renders `(...)`. mutsu now does the same.

The other two places that still produced an array-context lazy list are gone
too:

- the list-destructuring staging temp (`my ($x, @r) = 1..*`) holds the plain
  RHS list, and `@r` is an `Array` with a lazy tail as any assignment makes;
- an `Array` literal with a slipped lazy part (`[0, |(1 ... *)]`) is an `Array`
  with a lazy tail, so its `.WHICH` is an `Array` identity instead of a `Seq`
  one.

Nothing sets `LazyList::array_context` any more. S3c deletes the flag and the
readers that branch on it.
