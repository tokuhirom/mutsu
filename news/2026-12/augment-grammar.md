# `augment grammar` is parsed

`augment` accepted only `class` and `role`, so `augment grammar G { token t { ... } }` was a parse
error. It now accepts `grammar` too: the augment adds tokens, rules and regexes to the existing
grammar. Redeclaring a regex the grammar already has dies with rakudo's
"Package 'G' already has a regex 'TOP' (did you mean to declare a multi method?)" (#22737).
