# `EVAL` finds the types that a lexical class or module around it holds

`my class O { class I { } }; EVAL 'my O::I $x'` died with "Type 'O::I' is not
declared". The code of an `EVAL` now sees the members of the `my` packages around
it as types: in a declaration, a parameter, an attribute, and after `is` and `does`.

`Str.AST` finds them too, and more names agree with Rakudo 2026.12:

- `O::I` of the calling scope is a `Type::Simple`, and a constant `O::c` a `Term::Name`.
- `C::<x>` resolves to the package `C`.
- a subset in a module `M` has the full name `M::S`.

`multi infix:<+>` or `multi abs` in a program keeps the core routine's `is-pure`:
`&infix:<+>.^name` is `Operator+{is-pure}`.
