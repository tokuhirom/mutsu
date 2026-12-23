# Several small differences from Rakudo are gone

Rakudo 2026.11 is the reference (#23143).

- `sub f(+$v)` is a compile error: the `+` quantifier takes an `@` or a
  sigilless parameter.
- `Parameter.sigil` answers `\` for a sigilless parameter and `|` for a
  capture.
- `.classify` and `.categorize` with nothing to classify with say so.
- A double-quoted regex literal interpolates subscripts, as a string does:
  `/"$a.<m><k> b"/`.
- `$s.'uc'` and `"$s.'uc'"` report the missing parentheses, and `"@a[1 2]"`
  reports two terms in a row, when the program is compiled.
- `our $x is default(2)` starts at 2.
- `my @m is List = $((1, 2).Seq)` holds the elements of the Seq.
