# Blocks that store, push or call with `$_` cost less than half as much to call

A block handed to a sub or a method and called there, such as `{ $sum += $_ }`,
`{ @list.push($_) }`, `{ %seen{$_} = 1 }` or `{ process($_) }`, is called 2 to 3
times faster than before. So is one that ignores its argument (`{ $count++ }`).
