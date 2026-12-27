# `redo` in `.map`, `FIRST` in `given`, and comparators that answer no Order

- `redo` in the block of `.map`, `.flatmap`, `.deepmap`, `.duckmap`, `.nodemap`
  and `.hyper.map` runs the block again; it died with "Runtime error". So does
  `redo` in a block with a typed or optional parameter, in `.grep`, `.first` and
  the block of a `...` sequence.
- `FIRST` runs in the block of a `given`, `with` or `without`, on every entry.
- `do given` runs the `LEAVE`, `KEEP`, `UNDO` and `FIRST` phasers of its block; it
  left them out.
- The phasers of `given 2 -> $z { ENTER say $z }` see the parameter, and `POST`
  in a `given` sees the value of the block in `$_`.
- `given 2 { KEEP ...; UNDO ...; $_ + 1 }` as a statement runs `KEEP`; it ran
  `UNDO`.
- `if $x { LEAVE ...; @a.map({ .say }) }` as a statement runs its `.map`, before
  the `LEAVE`; so does a bare block.
- `next` in a `while`, `until`, `repeat` or C-style `loop` runs `LEAVE` and then
  `NEXT`, as at the normal end of an iteration.
- A `return` out of an `if`, `given` or bare block runs that block's `UNDO`; it ran
  its `KEEP`.
- `(do for @a { NEXT ...; $_, 5 })` collects the lists its body answers as they
  are; a loop with a phaser put each into an item, which `.flat` left alone.
- `.max`, `.min`, `.minmax`, `.maxpairs` and `.minpairs` look for an `Order` in what
  their comparator answers: `(3, 1, 2).max({ $^a.Str lt $^b.Str })` is 3.
- `.sort({ $^a <=> $^b })` compares strings as numbers: `<3 10 2>` as plain strings
  came out as 10, 2, 3.
- `.subparse` ignores `:c`, and `"(" ~ ")" \w+` calls `FAILGOAL` only after its
  opening text matched.

#25076
