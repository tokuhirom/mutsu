# A type object as the count of a built-in reads as in Rakudo

- `my Int $n; @a.head($n)` throws "Use of uninitialized value of type Int in
  numeric context". It said "No such method 'head'", and so did `pick`, `roll`,
  `flat`, `words`, `lines`, `chop`, `round`, `batch`, `samecase` and `samemark`.
- `rotate`, `skip`, `combinations`, `substr`, `log`, `exp`, `atan2`, `roots`,
  `split`, `subst`, `chomp` and `comb` no longer answer something for an
  undefined number or string that Rakudo refuses, and warn where it reads `0` or
  `""`.
- `"abc" x Str` warns, and `1 xx Int` throws instead of answering an empty list.
- `Set.Int`, `Bag.Numeric` and `IO::Path.Real` throw on the type object.
