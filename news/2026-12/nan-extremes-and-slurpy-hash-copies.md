# `5e0 max NaN` is 5, and a hash assigned from `*%v` can be written

`max` and `min` of two `Num`s answer the left one beside a `NaN`, as in rakudo;
three or more operands are still compared as a list, where `NaN` comes last.
`[\max]`, `.reduce(&infix:<max>)` and `.produce` follow the same rule, also for
which of several equal values is the answer (#25385).

A hash assigned from a slurpy `*%v` has a container for each value wherever it
lives: an attribute, a `state` or `our` variable, or one of an outer scope.
`$_++ for %!h.values` died there (#25394).
