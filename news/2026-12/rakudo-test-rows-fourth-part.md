# More answers of rakudo's own tests

A fourth set of differences that rakudo's own test files showed (#25020).

- A routine whose return type is a native type answers the unboxed value: `sub f(--> int) { True }` answers `1`, an enum value its number, an object of a subclass of `Int` a plain `Int`. A block and an `is rw` routine only check the value, as in rakudo.
- Every subscript of a hash with a coercion key type names the entry of the converted key. `my %h{Str()}; %h{1} = 2; say %h{1}` answered `(Any)`; slices, `:exists`, `:delete`, `:p`, bindings and nested stores looked the key up unconverted as well.
- A native type as a role's argument (`role R[::T] { has T $.x }`, `R[int]`) makes the attribute an ordinary one of the boxed type.
- `Int(::?CLASS)` is the coercion type `Int(A)`.
- `$object eq any(...)` calls the object's `Str` once for each eigenstate.
- `constant &MAIN` and `my &MAIN` run as the program's `MAIN`.
- `<->` blocks ignore `is copy`, as rakudo does.
- `class ::("Foo")` and the other package declarators take a name that is known while compiling.
- `self` in a default or a `where` clause of a method literal or a `my method` is the invocant (#25027).
- Refused while compiling: `enum $foo`, hashes and subsets of a native type, a package named by a variable, `has ($.a, $.b) = ...`, `my %h{5}`, an unknown `::?NAME`, and an `augment` that declares a type of the class again.
