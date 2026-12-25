# Slices among the targets of a list assignment take their values

`(%h<a b>, $x) = 1, 2, 3` gives `%h<a>` 1, `%h<b>` 2 and `$x` 3. Every slice
but one written as a list of positions used to take a single value, so later
targets got the wrong ones: `%h{@k}`, `@a[^2]`, `@a[@i]`, `@a[*]`, `@a[f()]`,
`@a[0;*]`.

The subscripts are read before the right-hand side and before any target is
written, as in Rakudo: `($i, @a[$i]) = 1, 5` stores into the element the old
`$i` names. A list of scalars, `(($a, $b), $c) = 1, 2, 3`, is a target too.
