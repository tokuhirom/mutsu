# An operand that is no number is refused

A `Pair`, a block or an object of a user class has no number, and rakudo has no
`Numeric` candidate for it. mutsu read such an operand as `0` or as its text's
length, so the program went on with a wrong answer (#23295):

```raku
say (a => 5) + 1;       # was 1
say (a => 1) < 2;       # was True
say sum(%(a => 1));     # was 0
# Cannot resolve caller Numeric(Pair:D: ); none of these signatures matches:
```

The arithmetic and numeric comparison operators, their routine forms
(`&infix:<+>`), `[+]`, `sum`, `x`, `xx`, `^`, `++` and `--` all refuse it now,
and the message names the coercion the operator asks for: `Int` for `div` and
`x`, `Real` for `%`, `mod` and the ordering comparisons, `Numeric` for the rest.

A smartmatch against a numeric literal follows rakudo 2026.11: a topic without
a number is just no match (`(a => 1) ~~ 1` is `False`). Only a topic whose class
descends from `Mu` alone dies.

A `Match` operand of `[+]`, `»+»` and `.sum` counts as the number its text
spells, as it does for a plain `+`: `[+] $/, 1` over a matched `1/2` is `1.5`
(it was `1`), and a text that is no number makes a `Failure`.
