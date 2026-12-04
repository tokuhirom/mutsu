# A method or block declared `--> T` composes `Callable[T]`

Rakudo mixes `Callable[T]` into every code object declared with a return type. mutsu
did that only for a `Sub`. A `Method`, a `Submethod` and a pointy `Block` each
reported the plain type. A comment in `dispatch_caret_name` claimed rakudo does the
same, but raku 2026.11 composes all four.

`.WHAT` and `.^name` now give `Method+{Callable[Int]}`, `Submethod+{Callable[Str]}`
and `Block+{Callable[Int]}`. These come from the same composition `Base but
Callable[T]` makes, so they are the same type object and smartmatch `Callable[T]`.
This covers anonymous methods, pointy blocks, and the method objects that
`.^find_method` returns. A method object follows the body it carries, which includes
a declarator's `WHEREFORE`. A block nested in a typed sub stays a plain `Block`.
