# A `fail` returns from its routine past a `try` without a block

- `sub f { try fail "no"; 5 }` answers the `Failure`, as in Rakudo: only the block of a `try { }` turns a
  `fail` into an exception. The same goes for `$exception.fail`.
- A `fail` in a `whenever` of a `react` block returns from the routine around it, as a `return` does.
- A `fail` in a `gather` or a `.map` block that is read after its routine has ended is an exception that the
  reader's `try` and `CATCH` see.
