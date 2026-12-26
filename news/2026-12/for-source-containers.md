# A `for` loop binds the containers its source has, and no others

- `for @a.kv -> \v { }` no longer stores the indexes into `@a`, and
  `for $map.values -> \v { v = 9 }` no longer changes an immutable `Map`.
- Writes now reach the elements in `for |@a { }` inside a `try`,
  `for %h{*} { }`, `for (@a[0] // 1) { }`, `for (@a) <-> $p, $q { }`,
  `for |%h { .value = 9 }` and `for @o.map(*.name) { }` with an `rw` accessor.
- `$_ ~= "z" for %h<a b>` and `$_ += 1 for @a[3, 4]` create the missing
  elements.
- An item without a container (a List of `.rotor`, a Pair of `%h.sort`, what a
  `gather` took) is refused by `<-> $v` and by an assignment to `$_`, as in
  Rakudo, where the write used to be lost.
