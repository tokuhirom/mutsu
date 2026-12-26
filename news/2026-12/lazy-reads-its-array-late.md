# `.lazy` reads its array when an element is asked for

`lazy @a`, `lazy @a.map(* + 1)` and `@a.lazy.map(...)` took the elements of `@a`
at the call, so a later write or push was not seen. They now read each element
when it is asked for, as in Rakudo:

```raku
my @a = 1..3;
my @l = lazy @a.map(* + 1);
@a[0] = 9;
say @l[0];    # 10, was 2
```

Also fixed: `(|@a) = 3, 4`, `(slip(@a)) = 3, 4`, `(@a.Slip) = 3, 4` and
`([,] @a) = 3, 4` assign to the elements of `@a`. They died with "Cannot modify an
immutable ...".
