# `@a X+= $r` sees its own stores through any name

- `my $r := @a; @a X+= $r`, `@a X+= f()` where `f` answers `@a`, and an array whose elements are bound to each other compute each pair from what the pairs before stored.
- `%h<x y> X//= (1, 2)` over missing keys gives 1 for both.
- `while COND -> $_ { }` no longer calls a block when the body only reads its topic, and runs about three times faster.
