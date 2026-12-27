# More differences found by rakudo's own tests

- A method, regex or sub whose last statement declares a `my method`, a
  `my regex` or, in a method, a `my sub` answers that routine. It answered
  `Nil`.
- `comb sum 1000 R, 2000: 2` reads `1000 R, 2000` as the list `sum` takes.
- `given 5 -> @row { }`, `if 5 -> %row { }` and `given 5 -> &code { }` die with
  `X::TypeCheck::Binding::Parameter`, which names the parameter. `Nil` is
  refused for `@row` too.
- A store through an undefined variable of a subset type makes the container of
  the type the subset stands on: `subset S of Array[Int]; my S $t; $t[0] = 42`.
- `.keys`, `.raku`, `.map` and the other listings of the type object
  `Hash::Ordered` answer as those of `Hash`. They died.
- `my %h{t}` with a sigilless variable or parameter `t`, or with a constant that
  holds a `$x`, is "Invalid hash shape; type expected" at compile time.
- `Hash.^parameterize(Int, Str, Int)` leaves the default value out of the type,
  and a key type of `Str(Any)` gives the plain `Hash[Int]`.
- `&uc xx 2` repeats the routine where it is reached through a constant or an
  expression. It was called.
- `.trans` with a closure leaves its last match in `$/`, and the closure of a
  string key sees the string there.
- `my ($a is onearg)` is accepted.
- In the last statement of a routine, a literal beside a native argument picks
  the native candidate: `sub via(int $p) { f($p, 1) }`.
- `nextsame` and `callsame` in a method of a class built on a core type reach
  the core method for the type object as well: `class X is Hash { method keys
  { nextsame } }; X.keys`. They answered `Nil`.
- A `given` with a parameter and an empty block answers `Nil`.
