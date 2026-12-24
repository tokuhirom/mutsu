# `also` applies from a nested block

`sub f { if 1 { also is rw } }` and `class C { { also does R } }` apply the trait to the enclosing routine or type, as in rakudo. A grammar takes `is hidden` and `also is hidden`, and `.^hidden` and `.^hides` answer on classes and grammars.
