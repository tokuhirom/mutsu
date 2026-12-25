# Matching a Seq against a type no longer runs its block

`$seq ~~ Seq`, `when Int`, `$seq ~~ *.defined`, `$seq === $seq` and
`$seq.can("map")` ran the block of a `.map` or `.grep` and dropped any exception
it threw, so a later read saw an empty list. They now leave the Seq unread, and
a match that does compare elements reports the exception. `.so` and `.not` ask
for one element only.

Also fixed:

- `[1, 2] ~~ :elems(2)` calls the method on a list, as on any other value. It
  was always false.
- `++«` and `--«` step nested arrays and bound elements whose containers an
  earlier `»++` made.
- `.=List` on a topic stores one item (`$(1, 2)`).
- `<Out::In::rule>` finds the `our grammar In` of a `my class Out`.
- `~~` between a fraction and a large number multiplied in 64 bits, so
  `4611686018427387904 ~~ <-4611686018427387904/3>` was true. It is now exact.
- `|$x` flattens a list, hash, Range or Capture that has a role or a value mixed
  in (`@list but Role`); it passed the whole value as one item.
- A `.map`, `.grep` or `gather` with a role mixed in no longer reads as empty in
  `say`, `.raku`, an assignment or a reduction.
