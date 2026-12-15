# `my Str $x := @a[0]` stores through the element's own constraint

A typed scalar bound to a container (`my Str $x := @a[$i]`,
`my Str $x := $s`) checks the bound value against its declared type once, as
rakudo does. A later `$x = 5` stores into the bound container under that
container's own constraint. It used to die with "Type check failed in
assignment to $x; expected Str" (#22306).
