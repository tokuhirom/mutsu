# A sub named as an operator is an `Operator`

`&infix:<+>`, `sub infix:<zz>($a, $b) { }` and every other sub named for an
operator are now of the type `Operator`, a subclass of `Sub`, as in Rakudo
2026.12. A parameter or a multi candidate can ask for one, `.raku` writes
`operator infix:<zz> ($a, $b) { ... }`, and `.category`, `.thunky`, `.iffy` and
`.properties` describe the operator.

`is tighter`, `is looser`, `is equiv` and `is assoc` on anything else (a plain
sub, a term, a method, a regex) are a compile-time `X::Comp::Trait::Invalid`.
They used to be accepted and to set the routine's `.prec`.

`.assuming` names the routine it makes after the original one,
`assumed.infix:<+>`, and the result is a plain `Sub`.
