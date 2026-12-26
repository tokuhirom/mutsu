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
- A `Nil` among the elements of `.classify` and `.categorize` goes into its
  bucket as `Any`.
- `%h.min` and `.max` with `:k`, `:v`, `:kv` or `:p` compare the values of the
  hash (or `Bag`, `Set`, `Mix`, `Pair`) and answer its keys. With a block, every
  element that ties is reported, also of a list: `(-3, 3).max(*.abs, :k)` is
  `(0 1)`.
- `.fmt` without a format, or with a separator, asks an element's own `Str`:
  `(P.new, 1).fmt("%s", ",")` printed `P<20>,1`. An undefined element is empty
  and warns.
- A regex in a list that is joined or stringified warns and is its name, as a
  regex alone is: `"{[/a/, 1]}"` is `" 1"`.
- `.new` works on a `Seq`, a `Slip` and a `Whatever`, as on their classes.
