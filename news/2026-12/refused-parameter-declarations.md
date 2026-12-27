# Parameter declarations that rakudo refuses are refused

- `is rw` on a parameter that is no `$` one (`sub f(@a is rw)`, `-> %h is rw`,
  `\x is rw`) is a compile-time error. An array or a hash can be written to
  without it.
- A `!`, `?` or trait after a sub-signature (`$x ($a) is copy`) is a
  "Malformed parameter": it comes before the parts (`$x is copy ($a)`).
- A call with the wrong number of arguments names the routine when its
  signature has a sub-signature: "Too few positionals passed to 'f'".
- `*.abs ~~ Int` prints rakudo's worry that the smartmatch is not curried.
