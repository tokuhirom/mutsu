# A word logical in a comma list takes the lists around it

`and`, `or`, `xor`, `andthen`, `orelse` and `notandthen` are looser than the
comma, but inside parentheses, brackets and subscripts mutsu gave them only the
element on each side: `(1, 2 and 3)` was `(1 3)` instead of `3`, and
`(1, 2 and 3 ... 5)` seeded the sequence with the `1`. They now take the whole
lists between them, a sequence takes only the seeds of its own operand, and a
comma at the end belongs to the last operand (`(1, 2 and 3,)` is `(3,)`).
