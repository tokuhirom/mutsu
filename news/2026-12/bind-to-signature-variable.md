# `:=` refuses every left side rakudo refuses

These are now compile-time errors instead of being accepted or failing at run time:

- `X::Bind::Rebind`: a constant or enumeration value (`constant p = 1; p := 4`), a type or package (`A := 3`), a routine, regex or lexical method (`sub g { }; &g := { 2 }`), a regex's parameter, and `$_` from a signature inside a nested block.
- `X::Bind`: a placeholder, `@_` and `%_`, `self`, a constant with a sigil, `$.x`, `$?FILE`, `$0`, a variable of a package (`$Foo::x`, `$GLOBAL::x`), a core routine (`&say`), and an expression such as `($a, $b)`, `($a)` or `$x + 1`.

Declaring `@p` or `%p` in a routine no longer makes its read-only parameter `$p` writable.
