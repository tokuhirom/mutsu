# Small differences found with rakudo's own tests, twelfth part

- `method ($!v) { … }` in a class body assigns to the attribute.
- The code of a regex run by a `BEGIN` can call the routines declared before it.
- `f(A: 1; 2)` with a type `A` passes `A` as the invocant; it was read as a label.
- `my @a[2] := …` is refused.
- An unknown pseudo type (`::?FOO`) fails with `X::NoSuchSymbol` in every type position.
- `use v5-some-module` loads a module; it was read as a language version.
- `use isms <Perl5>` lets `for (1; 2; 3)` stand.
- `Array[Int]()` is the coercion type `Array[Int](Any)`.
