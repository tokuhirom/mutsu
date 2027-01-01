# A `state` variable of a `.map` block is not the outer one

- In a `.map` or `.grep` block that runs element by element (`.iterator`, `$list[0]`), a `state $s` no longer changes a `my $s` around the block (#26027).
- `sub f(+@x)` given `$channel.list` has an Array again: `@x[0] = 9` works, and the elements are still read as they are asked for.
- `nextsame` in a user `postcircumfix` candidate with an adverb of its own (`@a[1]:flag`) answers `Nil`, as there is no built-in candidate for it, and so does `callsame` after `lastcall`.
