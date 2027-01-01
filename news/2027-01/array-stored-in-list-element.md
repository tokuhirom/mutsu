# An array variable can be assigned to an element of a bound List

`my @t := ($a, $b); @t[0] = @a` stores `@a` in `$a`; it died with "Cannot use
bind operator with this left-hand side". `%h[0] = %g` works the same way.
`(do { $a }, $b) = (@a, 1)` holds `@a` in `$a` as an item, as `$a = @a` does.
