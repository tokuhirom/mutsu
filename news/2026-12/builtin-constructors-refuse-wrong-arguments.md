# The constructors of built-in types refuse the arguments Rakudo refuses

`Rat.new(1, 2, 3)`, `Complex.new(1)`, `Str.new("a")`, `Proxy.new` without its
`FETCH`, `Date.new(2020)` and `DateTime.new(:hour(3))` made an object out of
whatever they were given. They now die with Rakudo's error (#23740): the check is
one table by type, `src/runtime/native_ctor/arguments.rs`, which runs before any
native constructor. `Sub.new`, `Block.new`, `Scalar.new`, `Instant.new` and the like
throw `X::Cannot::New`, and `.new` on a subset says that the type cannot be
instantiated. A named argument of `Array.new` or `List.new` is no longer an element.

`∘` takes Callables alone: `5 ∘ 4` made a Callable that died when it was called.

`unimatch` with a property knows all the names of that property's values
(`"A".unimatch("Latn", "sc")`, `"א".unimatch("Right_To_Left", "bc")`,
`0x301.unimatch("230", "ccc")`), from a table generated out of
`PropertyValueAliases.txt`, and `Any`, `Assigned`, `Decimal`, `Digit`, `Numeric` and
`ASCII` work without one (#23512).
