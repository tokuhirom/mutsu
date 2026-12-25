# String ranges step as in Rakudo, and `self` in an `our method` with a named invocant

- The elements of a string range, its `.reverse`, `.elems` and `[*-1]`, and a
  string sequence all come from one walk now (#23906): `"aa" ...^ "ad"` reaches
  `ad`, `("a".."zz").reverse` is lazy, `"a"..3` is empty, and `.rand` on a range
  of strings says to use `.pick`.
- A range of strings is a slice: `@a["1".."3"]`, `(^10)["1", "2"]`,
  `$buf["1".."2"]`, `%h{"a".."b"}:delete`.
- A sequence that starts from an allomorph steps by its number: `<1> ... 5` is
  `1 2 3 4 5` (the first element was listed twice).
- `(1.5..3).sum` and `(1.5..3) * 2` keep the type of the numbers.
- `Date + 1.5` is a number of days, and a `Complex` with an imaginary part,
  `Instant + Instant` and unknown `Date` units are refused with Rakudo's text.
- `self`, `$!a` and `$.a` work in an `our method m($s: $x)` or `my method` that
  is called as a function (#23895).
