# A `*@` slurpy keeps the elements of nested and lazy arguments

`sub r(*@r) { @r.raku }; r((1, (2, 3).map(* + 1)))` answered `[1]`: a `.map`,
`.grep` or `gather` inside a list argument had not run yet when the slurpy
flattened it, and its elements were lost. It answers `[1, 3, 4]` now, as in
Rakudo.

An array with a lazy tail (`my @z = lazy 1..*; l(@z)`, `l(0, @z)`) also lost
every element it had not read yet. The slurpy is now lazy itself and reads them
on demand. The same holds for `+@r`, for `*@r is raw`, and for the `where`
clause and multi dispatch over a slurpy. `set`, `bag`, `mix` and `sprintf`
flatten nested lazy lists the same way.

A `.map` block that writes a variable of the calling scope
(`r((2, 3).map({ $n++; $_ }))`) no longer dies with "Internal error: index out
of bounds" when the parameter runs it.
