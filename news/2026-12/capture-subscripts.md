# Subscript adverbs and stores on a Capture

`$capture<a>:exists` was always False, `:kv` and the like were empty, `:delete`
was silent and `\(1)[0] = 2` was dropped. They answer as in Rakudo, and
`pair(1, 2)` keeps its Int key (#23699).
