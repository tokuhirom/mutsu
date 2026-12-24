# Allomorphs keep both halves under a mixin, and coercions report their own errors

- `<0x1F> but True` lost its string half: it was named `Int+{...}`, was no `Str` or `IntStr`, and could not be passed to a `Str` parameter. It is now an `IntStr+{...}` that binds, compares (`===`) and renders as in Rakudo.
- `.uc`, `.chars`, `.flip`, `.comb` and other string methods of `<0x1F> but R` answered for the number (`31`); they read the string half.
- `sub f(Date() $x)`, `my Date() $x` and `--> Date()` given a bad string say "Invalid Date string ..." instead of "Impossible coercion". An exception thrown by the target's own `new` is passed on in the same way.
- `has Date() $.d` given a value that cannot be converted kept the raw value without a word. It throws.
- `Rat()` of `Inf` and `NaN` is `<1/0>` and `<0/0>`; `-Inf` crashed. `1e20.Rat` was cut off at 9223372036854775807.
