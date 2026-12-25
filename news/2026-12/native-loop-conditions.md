# Conditions of hot loops, and slices indexed by their own array

- A loop that has run often enough goes to native code. There, `while $x` and
  `until` took the `Rat` 0.0 for true, so a loop that counts a `Rat` down to 0
  did not end, and `if $s` on a string the loop appends to answered by the
  string's place among the variables, not by its text. Such loops now stay in
  the interpreter, or test the value.
- `@a[@a] = …` and `@a[@a.sort] = …` read the indices before they change the
  array; they stored to wrong places or died with "Index out of bounds".
- `%h ~~ (key => $matcher)` works with a matcher held by a variable, and a
  missing key counts as `Any`.
- `(^21).permutations.elems` is 21!, not 0, and reading those permutations dies
  as in Rakudo instead of giving none.
- `$n does Weekday(Tue)` gives the value the role of the enum again.
- A signature may end with `;;`.
- `(Int, Num).are` is `Real`; `unimatch(0x10FFFE, "C")` is True; from 6.e on
  `@shaped[9;9]:delete` is `Nil`.
- A `multi` on the other name that a `constant` gives an operator is accepted
  after a block ran an `EVAL`.
