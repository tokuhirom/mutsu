# A nested `my \e` no longer stands in for the enclosing one

- `e = 9`, `e++` and `e += 2` on a sigilless name that a closure, sub or
  method captured work when a nested scope of the body declares its own `my \e`.
- After `try { my \e = 9 }`, a block with a `CATCH`, a loop or a branch, an
  `EVAL`, a symbolic lookup or a closure sees the enclosing `\e` again, and
  whether it can be assigned to.
