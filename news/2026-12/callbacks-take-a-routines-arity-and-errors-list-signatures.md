# `.map` and `.grep` hand a routine as many elements as it takes, and calls are refused at compile time as in Rakudo

- `(1, 2, 3, 4).map(&infix:<+>)` is `(3 7)` and `.grep(&infix:<==>)` tests pairs: a routine handle and a multi say
  through their proto how many elements they take, lazily and with `.hyper`/`.race` too (#23872).
- A metaoperator over a routine that is no plain name works in every form: `X[&($code)]=`, `>>[&($code)]=>>` (#23871).
- A variable is allowed as the separator of a regex quantifier: `/a+ % $x/`, `/a+ % @s/`, `/a+ % $<n>/`.
- `.match`, `.subst` and `.parse` in a routine set that routine's `$/` in every case, and a failed or an empty
  `:g` match clears it (#23678).
- `sub f(Str() $x, Int $y) {}; f("a", "b")` is no compile error any more. As in Rakudo, the parameters of an `only` sub
  are judged from left to right, up to the first one that only the binder can judge; in the other direction, a call
  that fails a literal, native, parametric or destructuring parameter now is one.
- The signatures a "Cannot resolve caller" message lists are spelled as `.signature.gist` spells them, with defaults,
  traits, `where` and the return type. A method with a capture has no `*%_`, and `Str()` is shown as `Str(Any)`.
- `sub f($x,, $y)`, `:($x = 1 X 5)` and `for 1 -> $x 5 { }` are malformed parameters.
