# A class declared inside a type argument

`my Positional[my class X1 { method m { 42 } }] $t;` used to die with
`Undeclared routine: X1`, because the type's arguments were kept as text and
the declaration inside them never ran. The parser now declares a package
written as a type argument of a variable's type ahead of the variable and
spells the type with its name, so `$t.^name` is `Positional[X1]` and `X1` is
usable afterwards, as in rakudo. `.AST` keeps the `RakuAST::Class` as the
type argument, matching rakudo's tree, and `EVAL` of that tree declares the
package ahead of the variable again (#22668).
