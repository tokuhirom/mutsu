# `also` applies from a nested block, and an unknown trait on a sub is an error

`sub f { if 1 { also is rw } }` and `class C { { also does R } }` apply the trait to the enclosing routine or type, as in rakudo. A grammar takes `is hidden` and `also is hidden`, and `.^hidden` and `.^hides` answer on classes and grammars. `sub f is nosuch { }` in a program now fails with "Can't use unknown trait 'is' -> 'nosuch' in sub declaration."; it was silently ignored.
