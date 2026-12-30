# Nil into a bound hash or array, pointy topics, gists of endless elements

- `Nil` stored through an accessor, an `is rw` method or sub, or a sigilless name now does what `@a = Nil` and `%h = Nil` do: a hash refuses it and keeps its contents, and an array gets its default.
- `with $x -> $_ { ... }` and `if $x -> $_ { ... }` have a read-only `$_`, and the outer `$_` is back after `given 3 -> $_ { ... }`.
- `say @a` works when an element of `@a` is an endless Seq: it shows the first 100 values and `...`.
