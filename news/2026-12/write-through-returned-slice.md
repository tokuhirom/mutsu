# A slice a routine returns can be written, missing elements included

- `sub f { %h<a c> }; f()[1] = 5` creates the key `c`. It died with "Cannot modify an
  immutable List". The same goes for `@a[0, 3]`, `$h<a c>`, `%h<a><b c>`, `%h{@k}`
  and the slices of an attribute.
- `$o.m[0] = 5`, where the method answers a List (`method m { @!a[0, 1] }`,
  `method m { ($!x, 2) }`), writes the container in the List. The value was lost.
- `any($x).defined` is False for an `$x` bound to a missing element.
