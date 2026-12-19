# A closure over a loop-local `:=` element bind sees later stores

`for ^3 -> $i { my $x := @src[$i]; @c.push({ $x }) }` made closures that kept
each element's value at the time, so a later `@src[0] = 11` did not show
through `$x`. The binding is the element's container, as in Rakudo, so the
closures now read `11` (#22828). A bind to another variable of the loop body
still captures each iteration's own value.
