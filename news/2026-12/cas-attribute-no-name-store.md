# `cas` on an attribute, and on an `atomicint`, costs a third less

A `cas` loop on an attribute, the shape of a lock-free counter in a class, did
two needless things on every attempt (#12120):

- Before each `cas $!value, ...` the compiler stored the method's local copy
  of the attribute back by name. That store is older than `cas` swapping the
  instance's own attribute cell, which it does now, so it only cost time: it
  took more instructions than the swap itself.
- Storing an Int into an `atomicint` (or `int` / `Int`) variable ran the full
  type check and coercion. An Int needs neither, so that case now skips them.
  A value of the wrong type is still refused.

Measured on a release build (callgrind instructions), one iteration of the
`loop { my int $orig = $v; last if cas($v, $orig, $orig + $i) == $orig }`
idiom from `roast/S17-lowlevel/cas-int.t`, run once on a lexical and once on
an attribute, costs 21.8k instructions, down from 32.8k.
