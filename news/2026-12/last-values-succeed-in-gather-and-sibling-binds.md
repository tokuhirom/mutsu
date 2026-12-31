# `last do { … }`, `succeed` in a `gather`, and variables bound beside a namesake

- In v6.e a term behind `last` or `next` may start with a declarator, a prefix or a listop the
  parser knows as a keyword: `last do { 5 }`, `next my $x = 5`, `last say 5`, `last \(5)`,
  `last «a b»`. A recent change to the values of `last` had made most of these syntax errors.
- A `succeed`, or a `when` that matches, in the body of a `gather`, a `react` or a `once` ends that
  body. It escaped from the block and died before.
- `succeed` without a value reads as `Mu`.
- `$x := $o` in an ended block no longer answers for another variable `$x`: a typed `my Int $x`
  around the block keeps its type check, its `is default` and its `.VAR.of`.
- `state $x` bound with `:=` beside a second block that holds a `state` variable: from the second
  call on, leaving a nested block wrote the first call's value of the `state` variable over the
  variable it was bound to.
