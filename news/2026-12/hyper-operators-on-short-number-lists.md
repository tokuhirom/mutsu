# Hyper operators on lists of plain numbers are 4.6x faster

`@a >>+<< @b` on two lists of three `Num`s took about 1,340 ns and now takes about 290 ns
(release build, one machine, best of 4 runs; #23859).

`hyper_op_pair` asked every element what it is (an itemized list, a Junction, a Pair, a
hash, an object with its own operator) and looked the operator up again for each pair.
When both operands are a plain `List` or `Array` of `Int`, `Num` and `Rat` values, or one is
such a number, and the operator is `+ - * /` or a numeric comparison, the operator is now
decided once and applied in one loop (`src/vm/vm_hyper_numeric.rs`). Anything else, such as a
user's `infix:<+>` that could take numbers, a zero divisor or lists of different lengths,
goes the way it went before.
