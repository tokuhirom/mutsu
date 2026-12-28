# Compound type declarations check the visible package

`class O::P {}; module M { class O::P {} }` now raises `X::Redeclaration`
for `O::P` at compile time. The second declaration sees the same package
`O`. Declaring a new `O` inside `M` first gives it a separate place for
`P`. A compound type's `.^name` can still include the enclosing module.
