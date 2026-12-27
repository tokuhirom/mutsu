# The `S` metaoperator works over every infix

The sequential metaoperator `S` was refused in front of many infixes. It now
works over assignments (`$x S+= 2`, `$x Smax= 9`), `S**`, `S=>`, in and over
brackets (`1 [S+] 2`, `1 S[+] 2`), and beside another metaoperator (`1 SR- 2`,
`(1, 2) ZS+ (3, 4)`, `(1, 2) S>>+<< (3, 4)`, `1 S!eq 2`).

The combinations Rakudo refuses give its messages: `$x S:= 2` is "Cannot
sequence the args of := because list assignment operators are too fiddly", and
`1 S max 2` or `1 R max 2` is "Missing infix inside S".

`S=` and `[=]` assign one item whatever the target, so `@a [=] 1, 2` stores
only the `1`, and `my $x [=] 5` works in a declaration.
