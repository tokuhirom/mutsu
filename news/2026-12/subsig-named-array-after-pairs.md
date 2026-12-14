# A named `@` sub-signature part binds the value after `.pairs`

Once a Hash's pairs had been iterated (`.pairs`, `.first`, a `for` over them), destructuring that Hash with `sub d(%x (:@props!))` bound `@props` to the value's container, so `for @props` saw a single item (#22180). The binder now reads the value out of the container for a named `@` or `%` part, as it already did for a positional one. The part still aliases the Hash's Array.

CSS::Specification::Compiler's `t/compile.t` passes again. The trigger there was CSS::Grammar::Test's `json-eqv`, which walks the AST with `.first` before `compile(|$ast)` destructures it.
