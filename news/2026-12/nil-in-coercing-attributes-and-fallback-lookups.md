# `$!x = Nil`, Captures as values, and method lookups with a fallback

- `$!x = Nil` in a method resets a `has Str() $.x` to `Str`; it left the type
  `Str(Any)`. In a `has int $.x` or another native attribute it dies with
  "Cannot unbox a type object (Nil) to int." and the attribute keeps its value
  (#25689).
- Two Captures with Junctions are `===` when the Junctions have the same
  contents, and a named argument goes by its value:
  `\(:n(1)) === \(:n($x))` (#25684).
- `.^find_method`, `nqp::can`, `nqp::findmethod` and `nqp::tryfindmethod` ask
  the handlers of `.^add_fallback`; the `nqp` ones also ask a `FALLBACK`
  method (#25684).
