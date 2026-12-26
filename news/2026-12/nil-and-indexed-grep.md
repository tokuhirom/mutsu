# `Nil` has the list methods, and an indexed `.grep` waits to be read

- `Nil` answers `Nil` for a method it does not have. It did so for some it has,
  when they were given an argument: `Nil.fmt("%s")`, `Nil.skip(1)`,
  `Nil.classify({ ... })`, `Nil.roll(2)`, `Nil.deepmap({ ... })`,
  `Nil.split(",")` and others now see it as a list of one, or as the empty
  string.
- `sprintf("%s", Nil)` warns about the `Nil`.
- `@a.grep(&f, :k)`, `:kv` and `:p` run `&f` when the answer is read, as `.grep`
  without an adverb already did, so a later `@a[0] = ...` is seen.
- `({ ... } ∘ { ... }).arity` is 0, as the right-hand block's is, not 1.
