# Handlers, exit phasers and labels in nested blocks

- In a `given` or `with`, a nested block, `try`, `.map` block or called block
  whose own `CATCH`, `when` or `default` matched made the rest of the `given`
  body be skipped: `given 2 { try { die "x"; CATCH { default { } } }; say "z" }`
  printed nothing.
- `next LABEL` and `last LABEL` in the block of a `.map`, `.grep`, `.first` and
  the like leave the labeled loop; they only ended the item or the list.
- A `CATCH` or `CONTROL` beside `LEAVE`, `ENTER`, `KEEP`, `UNDO` or `FIRST` in an
  `if`, `with`, `given`, `when` or `default` block works. The `CATCH` was
  ignored, and any `CATCH` in a `when` was.
- `KEEP` and `UNDO` of a loop body judge the value of the `if`, `given` or block
  the body ends with. Those of a program's mainline follow rakudo: `UNDO` runs.
- An iteration that the body's own `CATCH` or `CONTROL` ended runs its `NEXT`.
- `.resume` in an outer `CATCH` goes back past a block with a `CONTROL`, and into
  a `gather`, which lost its remaining `take`s.
- `$!` holds the exception after a `CATCH` that left by `next`, `last` or
  `return`.
- A `CONTROL` sees a routine's `fail` as `CX::Return`.
- `await @promises` answers a list also for one promise, and `await` keeps an
  `Empty` or a `Slip`.
- `do { take 7 if $x }` and `try { take 7 }` have the value 7.
