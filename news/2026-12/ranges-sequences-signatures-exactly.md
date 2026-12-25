# Ranges, sequences, signatures and `callwith` closer to the laws

- A range compares integers exactly, however large: `10**30 ~~ (3..*)` and `2**64 ~~ 0..Inf` are true, and `2**53+1 ~~ 0..2**53` is false.
- An endless sequence of objects takes its direction from the last two seeds: `$date, $date.pred ... *` goes down, and equal seeds repeat.
- `$signature ~~ $other` compares parameter by parameter as Rakudo does: `|` takes what is left, and types, names and sub-signatures count.
- `is tighter(&infix:<~>)`, `is looser(&infix:<x>)` and the like put an operator right beside `~`, `x` and `+`.
- `callwith` and `nextwith` no longer go back to a narrower candidate that the first call passed over.
