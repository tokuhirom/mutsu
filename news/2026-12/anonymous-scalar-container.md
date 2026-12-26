# An anonymous scalar keeps its default, and `.value = …` its variable's rules

`(my $ is default(3))` in an expression answered `(Any)`, `my Any $ = (1, 2)`
held two items, and `state $` in a Pair was a bare value. Each is its variable's
container now. A list assigned through a Pair's `.value` is one item, a `Nil`
resets the variable to its default, and the variable's type is checked (#24605).
