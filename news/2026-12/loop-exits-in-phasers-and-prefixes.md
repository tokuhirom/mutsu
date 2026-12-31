# `next`, `last`, `redo` and `succeed` leave the right thing

- `NEXT { next }` and `LAST { last }` end the phaser. Before, the value of the
  pass was lost or the program died with "last without loop construct".
  `last` in the `NEXT` phaser of a `.map` ends the map.
  The phasers of the same kind that would run after it are skipped.
- The `NEXT` phasers of a `.map` block run last to first, as those of a `for`.
- `succeed` in a block with a `when` gives its value to that block, also in a
  sub or beside the `when`.
- `last` in the block of `.classify`, `.categorize` or `.classify-list` ends
  the walk and keeps the buckets made so far; `next` files the item where the
  one before it went, as Rakudo does. `redo` runs an `:as` block again.
- `redo` works in `for 1..4 -> $_, $y? { ... }`, which died with "Cannot assign
  to an immutable value"; so did an unrelated assignment after
  `$x := (COND and next)`.
- `once 5 for 1..3` and `try 5 for 1..3` have the value `(5, 5, 5)`, not `Nil`.
- A `.sort` key block that gives a Slip runs once for each element, not twice,
  and the `NEXT` and `LAST` phasers of a key block do not run.
- `Semaphore.new` takes `<3>`, an object of a subclass of `Int` and an `Int`
  with a role again, and `ThreadPoolScheduler.new(:max_threads(*))` answers
  `Inf` (#25675).
