# `&name.candidates` of a block-imported multi family lists only its own candidates

A block-scoped `use` binds an imported multi family in the block's lexical import set as a dispatcher, and that dispatcher hides an enclosing family of the same name (ADR-8751 stage 2). Calls already respected that. `.candidates` (and `.dispatchees`) did not: it looked the name up in the routine registry and listed the outer family's candidates next to the imported ones.

```raku
multi sub g(Num $a) { }
{ use M; say &g.candidates».signature }   # M exports multi g(Int $a)
```

This now prints `((Int $a))`, as rakudo does, where it used to print `((Num $a) (Int $a))`. The import-set dispatcher carries a marker, `multi_dispatch_lexical_family`, and `.candidates` lists its captured candidates for such a dispatcher (#19950).
