# `for @a.sort { ... }` goes in sorted order again

When the first element of `@a` was already the smallest one, a `for` over
`@a.sort` whose block uses `$_` in a call (`for @a.sort { @s.push: $_ }`) went
through `@a` unsorted. The loop now checks every element container it is given,
not only the first, before it takes the array itself for its source.
