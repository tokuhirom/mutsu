# `...` keeps every digit of big and fine numbers

Sequences such as `2**70, 2**71 ... 2**73` and `$n, $n - 0.25 ... $n - 1` for a
huge `$n` are computed exactly instead of turning into `Num`s or ending early.

An end written as a variable with more values after it (`1, 2, 3 ... $end, 7`)
no longer runs on forever.
