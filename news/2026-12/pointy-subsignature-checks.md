# A pointy block's sub-signature checks the value it takes apart

`for … -> ($a, $b)` and the same pattern on `given`, `with`, `if` and `while`
read as many elements as they named and ignored the rest. They now refuse what a
routine's sub-signature refuses: a wrong number of elements, a failed type,
literal or `where`, an unexpected name (#23618).

What a value is taken apart as follows its `.Capture` everywhere: a `Pair` or a
`Range` has no positional part, a `Pair` inside a list is a named part, a
`gather` is pulled, and `Int` cannot be unpacked. Before, `sub f(($a, $b))` took
`1..2`, and `(*%h)` given a `Pair` also got the pair's own key as a name.
