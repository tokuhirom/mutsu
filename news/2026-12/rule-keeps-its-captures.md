# A rule called as a whole pattern keeps its captures to itself

`'ab-cd' ~~ /^ <pair> $/` also filed the captures of `pair` in the outer Match,
and the match did not try another way through the rule. Both are now as in any
other pattern.
