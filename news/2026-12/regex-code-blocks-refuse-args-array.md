# `@_` in a regex code block is refused at compile time

A code block in a regex (`/ a { say @_ } /`, `<?{ … }>`, `<{ … }>`, also in a
token) takes no signature. Using `@_` or `%_` there read some other list; it is
now `X::Placeholder::Block`, as in Rakudo, unless the code around has already made
it a variable. An `@_` interpolated in the pattern (`sub f { $s ~~ / @_ / }`)
counts as the routine's own, so `f 9` no longer dies with "Too many positionals
passed".
