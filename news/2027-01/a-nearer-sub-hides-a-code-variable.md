# A nearer `sub q` hides an outer `my &q` in closures and run-time look-ups

With `my &q = …` and a block further in that declares `my sub q`, the block's
`&q(1)`, `::("&q")` and `&::("q")`, and the same and `EVAL 'q(1)'` in a closure of
the block, called the variable. They now call the sub, as `q(1)` did.

A `.map` block that assigns or binds a variable of its routine (`($n = 6) + 1`,
`$n := 4`) also reaches it again when an ended block had a `$n` of its own.

After a block with a `my $n` of its own and an `EVAL` or a regex with code in it,
a nested sub reads the `$n` of the routine, module or role around it again, and
code inside such a block no longer writes that one (a regression of #26142).
