# `is copy` arrays keep the caller's array intact, and `.map` writes its source

- `sub f(@v is copy) { @v[0] = 9 }` called as `f(@a.grep(...))`, `f(@a.sort)` or
  with a list of variables wrote the caller's elements. The copy now has
  elements of its own, and a `+@v is copy` is an Array.
- `@a.map(-> $p is rw, $q { $p = 8 })` lost its writes when the block had more
  than one parameter, and `@a.unique.map({ $_ = 9 })` when a method call stood
  between the array and the `.map`.
- `my @x = |%h, 3; @x.map(-> $v { ... })` dropped the Pairs of the hash, or died
  with "Too few positionals".
- `$_ = 4 for @objects.reverse».size` writes the attributes.
- `@a[1..2].head = 7`, `.tail` and `.first` of a slice write the element (#24772).
