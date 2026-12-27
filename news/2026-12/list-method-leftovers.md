# `.sum` refuses a numeric type object, and `.head(*-1)` of `1..*` works

`.sum` adds as `infix:<+>` does. A numeric type object among the elements only
warned and counted as zero:

```raku
say (1, Int, 3).sum;    # throws X::Numeric::Uninitialized (was 4)
```

`+` and the other numeric operators now refuse a subset of a number and an
enumeration as well (`subset S of Int; 1 + S`), which warned. A `Str` or `Any`
type object still only warns, and an array element that was never assigned adds
nothing.

Also:

- `(1..*).head(*-1)`, `.head(*)` and `.tail(*-1)` answer an endless list. They
  died with `No such method 'head'` or `Cannot tail a lazy list`.
  `(1..*).skip(*-2)` throws `X::Cannot::Lazy`; it skipped to 1000000.
- A shaped array has the string and number methods of `Cool`: `.uc`, `.words`,
  `.chars`, `.sqrt` and the others died with `No such method`.
- `.deepmap` of a native array answers one of the same type when the results
  fit.
- `.flat(:hammer)` takes a `Set`, a `Bag`, a `Mix` or a `Buf` apart.
- `eq`, `lt`, `leg`, `x`, `===`, `..` and their relatives throw
  `X::Multi::NoMatch` for an operand that is not `Any`: `Mu`, `Junction` and a
  class declared `is Mu`. `Mu eq "a"` warned and `3 === Mu` answered `False`.
  Two type objects are still compared (`Mu === Mu`).
