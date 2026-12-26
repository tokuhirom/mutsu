# Type arguments in a signature name the types of the scope around it

`my sub f(O[Int] $x)` or `my sub f(Array[C] $x)` in an `EVAL` that ran in a
block another routine called refused the right argument, because `O` or `C` was
looked up where the block was called. The compiler now records which types the
arguments name (#24363).
