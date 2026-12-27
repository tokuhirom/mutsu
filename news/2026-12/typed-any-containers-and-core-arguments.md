# Typed `Any` containers show their type, and more core methods refuse extra arguments

- `my Any @a` and `my Mu %h` show their type: `.^name` is `Array[Any]`, `.raku` is `Array[Any].new(...)`, and `my Mu %h{Any}` renders as `:{...}`. Binding a plain array or hash to a variable declared with `Any` is refused, as for any other element type.
- `.chomp`, `.Rat`, `.Date` and `.flat` refuse arguments on the types whose own method takes none (`<42>.chomp(2)`, `Duration.new(3).Rat(2)`, `Blob.new(1).flat(2)`), and `.Rat` of a `Rat` counts them as Rakudo does.
- `.name` answers `element` for a shaped array and is no method of a native array or a `Map`.
- `.Int` and `.Numeric` of a value that has no number (a `Regex`, a `Promise`) name the failed call; `ASSIGN-POS(*-1, ...)` does too.
- `<42>.new(2, "2")` makes an allomorph, `.join` on a type object derived from `List` needs an instance, and `.uniparse` reads the text of a list or range.

(#25128, #25031, #25096)
