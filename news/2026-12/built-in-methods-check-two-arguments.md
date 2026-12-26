# Built-in methods check a call with two arguments as Rakudo does

Calls that no candidate takes are refused instead of answered:

- more arguments than a method has: `(1, 2).first(1, 2)`, `.max(&by, 3)`,
  `.unique(2)`, `5.chop(1, 2)`; `.map(&f, 3)` throws `X::Cannot::Map`;
- a block, a routine or a pair where a text or a number is wanted:
  `"abc".split({ 1 })`, `"abc".index(2 => 1)`, `@list.rotor({ 1 })`;
- `.tree` with two numbers, `%h.classify-list(5, ...)`, `5.expmod((1, 2), 2)`,
  `"b".unimatch("Ll", 5)`, `$buf.subbuf-rw(2, "b")`;
- a value or an offset that `Buf.write-int8` and its relatives cannot store.

And these work now: `5.polymod(2..3)` and a list among the divisors of
`.polymod`, `.new` on a Range (`(1..5).new(2, 3)`), and `Capture.from-args`.
(#24485)
