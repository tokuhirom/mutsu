# A used-up `Seq` throws when it is shown, and `for` uses a `Seq` up

- `say $s`, `put`, `print`, `note`, `~`, `join` and the `.gist` or `.Str` of a
  list, hash or pair that holds a `Seq` whose elements an earlier read took
  throw `X::Seq::Consumed`. They showed an empty `Seq`: `()` or nothing.
- A `for` loop takes the iterator of the `Seq` it reads, so `for s { }; say s`
  throws, unless the `Seq` is cached (`s.cache`, or shown before). It stayed
  readable for every source but `.map` and `.grep`.
- A list that holds a `.map`, `.grep` or `gather` that has not run yet matches
  by its elements: `((1, 2).map(* + 1), 5) ~~ ((2, 3), 5)` was False.
- `.raku` of a used-up `Seq` in a `$` container is `$(Seq.new())`.
