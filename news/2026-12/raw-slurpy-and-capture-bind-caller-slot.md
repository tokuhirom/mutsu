# A raw slurpy element and a capture element bind the caller's own slot

ADR-19693 stage 4 has started. A `*@a is raw` slurpy and a `|c` capture now bind a caller local to its container, not to a by-name copy, whenever the call-frame record names that local. The general binder promotes the caller's slot to a shared cell in place, the same way stage 3a does for a positional `is rw` parameter. That cell becomes the element. Nothing is installed under the caller's name, and nothing is written back by name when the call returns.

Two answers were wrong before this change and now agree with rakudo:

- `sub f(*@a is raw) { @a[0].VAR.name }; sub g() { my $a = 1; f($a) }` answered `No such method 'name'`. It now answers `$a`.
- `sub ss(*@a is raw) { @a[0] = 'x' }; sub i() { my Int $a = 1; ss($a) }` silently stored `'x'` in an `Int` variable. It now throws `X::TypeCheck::Assignment`. The promoted cell carries the type constraint that the argument's `VarRef` resolved in the caller's frame.

A gdb count over a probe of the remaining argument shapes now finds no `rw_bindings` entry for either shape. Plain, named, method, assignment and closure-relayed `is rw` arguments were already container-bound.
