# A `my enum Str` or `my subset Int` hides the core type in its own scope only

- `{ my enum Str (:A<f>) }; say "a" ~~ Str` says `True` again after the block. The same holds after a routine that declares such an enum, and after an `EVAL` that declares an enum or a subset.
- Under `my subset Int of Any where ...`, later assignments to a `my Int` variable, stores into a `my Int @a` or `my Int %h`, and calls of a routine with an `Int` parameter are checked against the subset. Before, a plain number got through.
- A sibling block's `my subset Int` or `my subset int` no longer switches off, or takes over, the check of the core type.
- A call of such a name, `Str(1)`, converts to the type the scope declares: an enum's value, or what a class's `CALL-ME` returns.
- A `multi` candidate over a class such as `class Date { }` is registered once. It was registered twice, and a call died with "Ambiguous call".
