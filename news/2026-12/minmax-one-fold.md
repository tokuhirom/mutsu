# `minmax` follows Rakudo's rules everywhere

The operator, `[minmax]`, the routine, the method and `minmax=` each computed
their bounds their own way. They now share one fold: `$y minmax= 4` twice over
an undefined `$y` accumulates instead of building a broken range, a range
operand keeps its excluded ends (`(1..^5) minmax 7` is `1..^7`), undefined
values take no part, and a number with a word (`(1, "b").minmax`) dies as
`1.."b"` does.

`.roots` answers a `Seq` and refuses a string that is no number, and the
"Use of uninitialized value" warnings of `cmp`, `leg`, `eq`, `abs`, `sqrt` and
their relatives name the variable.
