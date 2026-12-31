# A `.map` or `.grep` in a list runs when it is read

`[@a.map(&f), @b.grep(&g)]`, `@x = $(@a.map(&f))`, `$o.x = @a.map(&f)` and a
`*@r` parameter keep an itemized `.map` or `.grep` without running it. Before,
the block ran at once, even when nothing read the element.

What reads such an element finds its values: subscripts such as `$x[0;1]` and
`@a[$x]`, hyper operators and hyper method calls, `eqv` and `cmp`, sets and
bags, hash keys, `.Int` and `.Str`.

A callable that a sub got as an argument is no longer mistaken for the routine
of the same name that an imported module declares.
