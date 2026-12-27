# Fix the distributions the REA sweep of December 27 lost

- `DateTime.new`, `Proxy.new` and other core types work again in a program that declares or loads `module DateTime::Something`.
- `5 => *` called while a `given $w { when ... }` of the caller runs holds its own argument, not `$w`.
- `(gather ...).map({...}) X $object` is no longer lazy: an object, a Pair, a Rat or a Hash is a finite operand of `X`.
- A method that a role adds with `^add_multi_method` may take the role's type parameter as a parameter type; it ranks below `Any` and wider than any other type, as in Rakudo.
- `Inner::f()` in `module M` calls the code object that a trait gave `M::Inner::f`, so an `is native` sub of a nested class runs (Cairo's PDF and SVG surfaces).
- `&Private::write` names the routine of a module's `my class Private` when the module is loaded.
