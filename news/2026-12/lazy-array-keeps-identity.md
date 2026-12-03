# A lazy array keeps its identity

`my @a = 1, 2; @a = 1..*` used to replace the array with a separate lazy-list value. `@a.WHICH` changed and read `Seq|…`, and a `:=` alias no longer saw the variable's container. In rakudo an `Array` is one object, and a lazy assignment stores into it.

`ArrayData` now carries the unreified lazy source after its reified prefix (`lazy_tail`, ADR-19760). An unbounded range assigned to an `@` variable is stored into the array in place, so the array keeps its `.WHICH` and stays an `Array`. The VM reifies the tail where a read needs it: a subscript, an element store or `++`, `:exists`/`:delete`, `shift`/`splice`. Method calls, `for`, slips and `.map` read the array as a lazy view of the reified prefix followed by the rest of the source. `push`/`pop`/`append` refuse with `X::Cannot::Lazy`, as rakudo does. A copy (`my @b = @a`) is a new lazy array.

The other lazy sources an `@` variable can be assigned (infinite sequences, `lazy`, user iterators, attributes, `our @A`) still use the old representation, and move over in later stages of the ADR.
