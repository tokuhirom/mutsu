# A type object's user `perl` renders inside a container's `.raku`

`class P { method perl { "pp" } }` rendered as `pp` under `P.raku`, but as the
bare name inside a container: `[P].raku` gave `[P]` and `(a => P).raku` gave
`:a(P)`, where rakudo gives `[pp]` and `:a(pp)`. The container renderer only
dispatches a leaf the pure predicate `needs_raku_dispatch` flags, and that
predicate has no registry. It now flags a type object whose name is not a CORE
type, so a user class's type object renders through its own `raku`/`perl`.
Containers of CORE type objects (`[Int, Str].raku`) keep the pure path, and a type-object Pair or object-hash key still renders by its name (`(P) => 1`), as in rakudo (#21323).
