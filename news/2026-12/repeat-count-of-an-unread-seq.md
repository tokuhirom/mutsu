# A list where a number is wanted counts its elements

`7 xx @s.map({ ... })` gave an empty list and `"ab" x @s.grep(...)` an empty
string, because the count of a list that had not been read yet was 0. The list is
now read first, also in `[xx]` and `[x]`. A Range of strings (`7 xx ("a".."c")`)
counts too.

The built-in methods that take a number do the same with a list: `.substr`,
`.head`, `.tail`, `.skip`, `.rotate`, `.pick`, `.roll`, `.combinations`,
`.indent`, `.chop`, `.roots`, `.round` and `Int.base`. Before,
`"abcdef".substr(0, @s)` and `.rotate(@s)` gave a wrong value, and
`10.base(@s)` died.

`.words`, `.lines`, `.comb` and `.split` count a list given as the limit;
`"a b c".words(@s)` died. And `1 ... @s.map({ ... })` ends: a Seq on the right
was not taken for the list of end points that it is, so the sequence ran on
without an end.
