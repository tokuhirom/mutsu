# String operators stringify each eigenstate of a Junction operand

`any($obj) eq 'x'`, `any($obj) ~ 'x'` and `"…$junction…"` now stringify
every eigenstate through its own `.Str`, as rakudo does. Before, the string
coercion skipped a Junction operand, so the threaded comparison saw the pure
stringifier's `Cls<id>` text and answered False, and an interpolation rendered
the junction as one string instead of autothreading over it.

Perl6::TypeGraph's `t/04-typegraph.t` compared `$type.super.any eq 'List'`
over objects that `handles <Str>`; it failed there and then hung building the
failure diagnostic. It now passes all 8 tests, as on rakudo.
