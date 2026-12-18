# Element stores into typed arrays and hashes, and object stores, take the lean lane

`%h{$k} = $v` and `@a[$i] = $v` into a typed local (`my C %h`, `my Int %h`,
`my Str @a`) used the general element store, as did any store of a class
instance, even into an untyped container. The lean element lane now takes
both (ADR-22584 slice 3). For a typed container, the lane checks that the
container carries the variable's element type and that the value plainly is
one: an `Int`, `Str` or `Num` for that builtin, or an instance of exactly
that class. Anything else (a subclass, a role, a subset, a smiley type or a
coercion) still goes through the general store.

Per store (callgrind, profiling build): `my C %h` 28,978 → 2,821
instructions, `my Int %h` 26,042 → 2,150, `my C @a` 28,701 → 2,635, an
object into an untyped hash 6,291 → 2,103, and into an untyped array
5,068 → 1,904.
