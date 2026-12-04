# `take()` without an argument dies as rakudo's does

`take()`, a bare `take`, `take(|())`, and a call through `&take` with no argument
took `Nil` silently. They now die with rakudo's
`take without parameters doesn't make sense`, which comes from its `multi sub take()`
candidate. `take-rw` also gets a call form: `take-rw()` gives the matching
`take-rw without parameters doesn't make sense` instead of an `Undeclared routine`
compile error, and `take-rw($x)` takes like `take-rw $x`.
