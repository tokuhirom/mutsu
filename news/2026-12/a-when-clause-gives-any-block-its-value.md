# A `when` or `default` clause gives any block its value

A clause that matches ends the block it stands in, and its value is the block's. That worked for
`given`, `do { … }`, `for` and a sub's body, but `do if 1 { when * { 4 } }` died with "succeed without
when clause" or gave nothing, and so did `do unless`, a parenthesized `(if …)`, `do while`, `do loop`,
`do repeat`, `lazy for`, and a sub that ends in such an `if`. They all answer the clause's value now,
and a loop goes on with its next iteration (#23983).

A block with a `CATCH` lost the clause's value (`do { CATCH { … }; when * { 4 } }` was `Any`), and a
`CONTROL` block was offered the end of a clause. Rakudo offers it only the statement `succeed`, and
mutsu does the same now.
