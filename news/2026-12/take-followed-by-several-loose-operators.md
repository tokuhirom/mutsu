# `take` keeps every `and` / `or` after it

`take 1 and f() and g()` ran only `g()`: the operands between the first and the last loose operator
were dropped, so `f()` was never called. The operators apply to the `take` call now, all of them in
order, as in rakudo.

- `take 1 !and 0` no longer ends in an internal error.
- `take-rw $x and f()` takes `$x`, not the result of the `and`.
