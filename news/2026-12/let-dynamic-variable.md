# `let $*X = ...` temporizes a dynamic variable

The `let` statement accepted the plain spelling of a variable and the attribute
twigil `!`, but not the `*` and `?` twigils that `temp` already handled. So
`let $*CWD = 't/test_data'` was a parse error ("Two terms in a row"). `let` now
reads the same twigils as `temp`: the dynamic variable is set, and it is
restored when the block fails. Text::Fortune's test suite, which starts every
file with `let $*CWD = ...`, now matches rakudo on all six files.
