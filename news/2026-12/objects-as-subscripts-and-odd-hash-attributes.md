# Objects as subscripts, odd hash attributes, `callsame` under `.*`

- `@a[$obj]` reads the object with its `.Int` in every form: slices,
  assignment, `++`, `:exists`, `:delete`, ranges and buffers. The assignment
  died with "Index out of bounds" and a slice answered `Any`.
- `class A { has %.x }; A.new(x => (1,2,3))` dies with
  `X::Hash::Store::OddNumber`; the attribute held the list.
- `say $obj` uses the object's own `raku` when its class has no `gist`.
- `callsame`, `nextsame` and `callwith` work in a method called by `.*` or
  `.+`, and both call the submethods of parent classes.
