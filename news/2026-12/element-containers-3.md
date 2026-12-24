# Proxies in lists, `{ k => %h{$_} }`, and `{;}` as a callback

- `.map({ k => %h{$_} })` works. The braces were read as a hash composer,
  because a `$_` or `$^x` inside a hash subscript did not count as belonging to
  the block, and the call died with "Cannot map a Seq using '{:k(Any)}'".
- A block without a statement (`{;}`) given to `.map`, `.grep` or `.first`
  answers `Nil`. It handed its argument back.
- `.sum`, `.min`, `.max`, `.minmax`, `.Set`, `.Bag`, `.Mix`, `.classify`,
  `.categorize`, `.produce` and the set operators read the value of a `Proxy`
  among the elements of a list, also one an array element is bound to.
  `($proxy, $proxy).sum` was 0.
- `@a[0] := $baghash<k>` and `@a[0] := $buf[1]` bind the element itself, so both
  sides follow a store. They bound a copy of the value.
- `.flatmap` hands out the containers its block returns, as `.map` does, and so
  does a `.map` block that answers a Pair of the topic (`{ x => $_ }`) in a
  loop's source.
- `:delete` of a position of a Range, Seq, Capture, Str or number dies with "Can
  not remove elements from a …" instead of doing nothing.
- `.map(*)` and `.map(%h)` die with `X::Cannot::Map` and rakudo's text.
- Reading an element at the end of a block (`{ @x[3] }`) while other threads
  resize the array no longer fails with "range start index … out of range".
