# A `for` loop with a capture after positionals takes one element at a time

`for 1..4 -> $a, $b, |c { }` took chunks of two. The signature's count is
`Inf`, so rakudo hands the block one element per iteration and binds the whole
signature to it: `-> $a, $b, |c` dies with "Too few positionals", and an
optional `$b?` stays unbound. mutsu now does the same (#22784).
