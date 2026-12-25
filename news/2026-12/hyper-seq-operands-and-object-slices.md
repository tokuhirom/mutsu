# Hyper sequences are read once everywhere, and Iterable objects slice

- What reads a `HyperSeq` or `RaceSeq` without a method call now counts as a
  read: `for`, a store to an array or hash, `|$s`, `[+]`, `Z`, `X`, `eqv`, the
  set operators, `>>.m`, `+@a` and functions such as `first` take its one
  iterator, while `~`, `+`, `==`, a subscript, `>>+>>`, an `@a` parameter and
  `print` cache its elements. A read after the iterator is gone throws
  `X::Seq::Consumed` (#24302).
- The two classes are not `Cool`: `.words`, `.uc`, `.Rat` and the like of one
  throw `X::Method::NotFound`.
- `my @a = $s`, with a hyper sequence in `$s`, stores one element.
- `@a[Few.new(2, 1)]` and `%h{@few}`, with an object of a `List` subclass or of
  a class that does `Iterable`, are slices of what it iterates, for reads,
  assignments, `:exists`, `:delete` and `:kv`. In a `$` such an object is still
  one index or key (#24303).
- A regex literal in a method finds the rules of a grammar that the class or
  role body declares: `<In::as>` with `my grammar In` in the class (#24286).
- `-> $k { %h{$k} }` asks an object key for its `.Str`, as `%h{$k}` elsewhere
  does.
