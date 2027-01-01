# What a list holds without a container cannot be assigned

These assignments were accepted and had no effect, or wrote the wrong place.
They now die, as in Rakudo:

- to the topic of a `.map`, `.grep` or `.first` over a list of values that
  another operation made: `(@a Z @b).map({ $_ = 9 })`, and the same for
  `.rotor`, `.batch`, `.keys`, `.pick`, a `.map` before it, `gather`, a hyper
  operator, a sequence. `%h.kv.map({ $_ = 9 })` dies at the key;
- to an element bound to an item of a List or a Map: `@z[0] := $l[0]; @z[0] = 2`;
- to a raw parameter of a pattern that took such an item:
  `for ((1, 2),) -> ($a is raw, $b) { $a = 3 }`, and to an element of the
  slurpy in `sub f([$p, *@r])`.

A block that answers `|@a`, and a sub that answers `|@x` of its parameter, hand
over the elements of the array: `sub f(@x) { |@x }; $_++ for f(@a)` writes `@a`.
