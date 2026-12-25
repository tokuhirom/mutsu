### Values read as lists, and `deepmap` that keeps the type

- `my $x = (Any,).Seq` keeps the `Seq`; it became `Any`.
- `deepmap`, `duckmap` and `nodemap` of a `Bag`, a `Mix`, a `SetHash` or a
  `Map` answer the same type: `bag(1, 1).deepmap(* + 1)` is `(1=>3).Bag`.
- `Signature`, `Parameter`, `Semaphore`, `$*KERNEL` and other objects that are
  no list have the list methods of `Any` (`.list`, `.head`, `.pairs`, ...).
- `$capture<a b>` is a slice; it was `Nil`.
- `Date.today(:&formatter)` uses the formatter, and the `Capture` of a date has
  `daycount` and `formatter`.
- `Any.minmax`, `Any.batch(2)` and `Any.toggle(...)` die as in Rakudo.
