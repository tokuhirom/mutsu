# A sigilless parameter holding its caller's Array or Hash queues no writeback

A sigilless parameter (`\v`) bound to an `@` or `%` argument is the caller's
`Array` / `Hash` node itself: element stores, `push` and `v = LIST` (an in-place
`STORE`, `SigillessAggregateStore`) all write into that node. Two places still
copied the parameter's value back along its `__mutsu_sigilless_alias::` chain
by name and queued every hop for the caller's slot drain:

- the general sub exit's flush of each sigilless parameter
  (`call_compiled_function_named_inner`);
- the alias walk of a `SetLocal` to a sigilless name.

Both now skip a hop whose variable already holds the very node being written,
so nothing is copied and nothing is queued (ADR-19693 D1). The
Array::Sorted::Util relay shape (`ins(\haystack)` → `find-pos(\haystack)` →
`put-in(@a, …)`) was the largest of these sources. On the instrumented count of
by-name drains over `t/` (#19693), the sigilless and `@`/`%` sources fall from
about 100 to the handful that are real writebacks (a `does` rebless, and a
callee lexical that shares the caller variable's name).

`t/routines/signature/sigilless-param-aggregate-relay-keeps-node.t` pins the
behaviour against rakudo.
