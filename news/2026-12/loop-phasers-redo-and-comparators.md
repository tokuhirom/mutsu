# `redo` in `.map`, `FIRST` in `given`, and comparators that answer no Order

- `redo` in the block of `.map`, `.flatmap`, `.deepmap`, `.duckmap`, `.nodemap`
  and `.hyper.map` runs the block again; it died with "Runtime error".
- `FIRST` runs in the block of a `given`, `with` or `without`, on every entry.
- `next` in a `while`, `until`, `repeat` or C-style `loop` runs `LEAVE` and then
  `NEXT`, as at the normal end of an iteration.
- A `return` out of an `if`, `given` or bare block runs that block's `UNDO`; it ran
  its `KEEP`.
- `.max`, `.min`, `.minmax`, `.maxpairs` and `.minpairs` look for an `Order` in what
  their comparator answers: `(3, 1, 2).max({ $^a.Str lt $^b.Str })` is 3.
- `.sort({ $^a <=> $^b })` compares strings as numbers: `<3 10 2>` as plain strings
  came out as 10, 2, 3.
- `.subparse` ignores `:c`, and `"(" ~ ")" \w+` calls `FAILGOAL` only after its
  opening text matched.

#25076
