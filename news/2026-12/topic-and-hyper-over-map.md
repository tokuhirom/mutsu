# Reading `$_` and `.map(...) «+» 1` after the elements were handed out

After `my $s = @a.sort` the elements of `@a` live in containers of their own,
and every read of `$_` in a later `@a.map({ … $_ … })` went through the long
search for a variable by name. It is a direct read again.

`@a.map(…) «+» 1`, and any other hyper operator with a `Seq`, a range or a
`gather` of numbers on one side, now produces the numbers first and combines
them in the same loop that two lists of numbers get.

A hyper operator that calls a sub, `@a.map(…) «[&f]» 1` or an operator
declared inside a block, answered an empty list when the `.map` had not been
read yet. It applies the sub to every element now.

`$x ~~ Inf | -Inf`, a number against a junction of numbers, compares the
numbers directly.
