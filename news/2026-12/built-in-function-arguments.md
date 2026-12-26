# Built-in functions refuse the arguments no candidate takes

mutsu's built-in functions read whatever they were given. `keys($a, $b)`
ignored its second argument, `reduce(5, 2)` was `2`, and `trim((a => 1))` was
the text of the pair. A call is now judged by the signatures of Rakudo's
candidates before the function runs, and refused with Rakudo's error (#24441).

- Calls that Rakudo takes and that died now work: `round(5, $list)`,
  `chop("abc", $list)`, `gist(1, 2)`, `is-prime((3, 1, 2))`, and `head(5)`,
  `tail(5)`, `skip(5)` and `grep(5)` without any values.
- `(Str, 2).map(&abs)` and `(Str,).map(&uc)` warn about the undefined value, as
  a call by name does. The first one died with "Unknown function: abs".
- `permutations((1..4))` arranges the elements of the range, not `0..3`;
  `combinations(2.5)` counts to 2; `floor(True)` is `True`, not `0`.
- A string that is no number throws `X::Str::Numeric` in `log(5, "b")`,
  `atan2(5, "b")` and `is-prime("b")`.
- `uc`, `chars`, `flip` and the other text functions refuse a `Whatever`, a
  `Pair`, a code object, a `Set` and a `Date`, which are no `Cool`.
- `1.5.round({;})` names the coercion that failed instead of a missing method,
  and an object of a class declared `is Real` is a `Numeric`.
