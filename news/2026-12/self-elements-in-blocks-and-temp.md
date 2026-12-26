# `self<k> = v` in an inner block, `temp` on elements behind `self` and calls

- In a method of an `is Hash`, `is Array` or `is BagHash` class, a store to an
  element of `self` in a bare block or a `try` body changed a fresh plain Hash
  and made `self` that Hash. It now reaches the object.
- `temp` and `let` accept an element behind any expression that hands out a
  container: `temp self<L> = 3`, `temp f()<a>`, `temp %.h<a>`, `let @a[1]<k>`,
  `temp $p.h<a><b>`. `temp` on an element of an `is Hash` / `is Array` object is
  undone at the end of the scope.
- An `our` declaration anywhere in a role's body (`enum`, `class`, `constant`,
  `our $x`, ...) is refused when the program is compiled, before any statement
  runs, as in Rakudo.
- The body of a parametric role composed through another role (`role R does
  P[5]`) sees its argument: `role P[$x] { my $n = $x; ... }` left `$n`
  undefined.
- `&g.package` of a `sub` declared in a method answers the class or role the
  method was written in. It was `GLOBAL`.
