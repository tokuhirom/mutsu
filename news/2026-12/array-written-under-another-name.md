# Arrays and hashes written under another name

- `given @a { .=map(* + 1) }` emptied the array, and `for @a, @b { .=reverse }`
  died. Both assign to the array.
- `sub f(@q) { @q»++ }` steps the elements of the caller's array, and
  `%w<k> »+=» 1` writes into the array the element holds.
- `my Array $a; my $r := $a; $r = 5` is refused as `$a = 5` is.
- A shaped array keeps its shape in `my \p = @a; p = 4, 5`. `.++ for p`,
  `for $r[] { $_ = 0 }` and `$r.map({ $_++ })` write its elements.
- `$array<z>++` and `$hash[0] := 5` die. The first was silently ignored, the
  second added the key "0".
