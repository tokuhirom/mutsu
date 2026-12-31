# Elements of native arrays in loops, and a Proxy as the topic

- `for @a -> $x is rw, $y is rw { … }` over a native array writes to its
  elements. Every element became 0, and a `str` array crashed the program.
- `s///`, `tr///` and `$_ ~~ s///` store through a topic that is an element of
  a native array or a `Proxy`.
- `cas($_, …)` and the atomic operators work on such an element.
