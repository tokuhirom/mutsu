# A `repeat` loop in a lazily read `gather` runs to the end

`for gather { repeat { take ... } until COND } { ... }` stopped after about
65 elements, although its condition was still false. When a `for` loop reads
a `gather`, the gather body is paused at a `take` and continued on the next
read. A `repeat` loop could not be continued, so the gather ended at the
first pause after the first batch. `while`, `until`, `loop` and C-style loops
were not affected.

A `repeat` loop now pauses and continues the way those loops do. It continues
right after a `take` in its body, inside a loop nested in its body, or just
before its condition.

Found through Algorithm::DawkinsWeasel, whose `evolution` gather is
`repeat { take self } until self!evolve`. Its `t/01-basic.t` now reaches the
target phrase on every run.
