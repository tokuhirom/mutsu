# Two blocks of a routine can each have a `my sub` of the same name

In a loop whose `if` and `else` branches each declare a `my sub k`, the second
pass ran one branch's `k` with the other branch's variables. A nested sub now
always uses the variables of the block that declared it.
