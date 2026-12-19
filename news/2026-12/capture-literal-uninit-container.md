# `\($t)` keeps an uninitialized `$t`'s container

`my $t; my $c = \($t); $t = 5; say $c[0]` printed `(Any)`: a capture literal
took the value of a variable that still held its type object, while an
initialized one kept its container. Both now keep the container, as rakudo
does, so a later assignment shows through the Capture (#22808).
