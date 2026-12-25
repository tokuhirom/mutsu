# Methods called on a value of another built-in type answer as in Rakudo

- `("a".."c").Num`, `.abs` and `.sqrt` count the elements of a string range,
  and `(1..4).Hash` and `.Map` pair up its elements.
- `Buf.new(3, 1, 3).unique`, `.flat`, `.Set`, `.Mix`, `.classify` and the set
  operators read the numbers of a buffer, not the buffer as one element.
- `49.7.unival` reads codepoint 49, `(1, 2).NFC` the string `"1 2"`, and
  `True.expmod(2, 3)` is 1 (it was 0).
- `5.values` is a `List`, `Int.reverse` a `Seq` of the type object, `Int.Hash`
  the empty hash, and `<7>.first` keeps the allomorph.
- Calls that used to answer something wrong are refused: `Date.sin`,
  `Date.fmt("%03d")`, `Version.new('1.2').sum`, `(a => 1).reduce(&[+])`, `Buf.codes`, and a
  hash filled from one code object (#24128).
