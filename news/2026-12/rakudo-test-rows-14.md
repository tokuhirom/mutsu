# Native constants, `state` in `POST`, and two smaller fixes

- `my int constant P = 5` is a native value also inside a block, so a lone
  `multi foo(int)` takes `foo(P)`.
- `while … { POST @r.push: (state $n = 10)++ }` keeps `$n` from one turn of the
  loop to the next.
- `$object ~~ 42` handles the Failure that the object's `Numeric` method answers.
- `.map({ $slip })` over a variable that holds the type object `Slip` puts
  `Slip` in the result, not the variable.
