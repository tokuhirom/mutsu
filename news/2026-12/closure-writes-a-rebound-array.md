# A closure writes the array that its variable is bound to now

`my @al := @a; my &w = { @al[3] = 1 }; @al := @o; w()` wrote `@a` and bound
`@al` to it again. The element is now stored into `@o`. The same holds for
slices, `:=` of an element, `temp`, and hashes. An element deleted in a closure
(`{ @al[0]:delete }`) no longer cuts the variable off from a later `@al := @o`.
