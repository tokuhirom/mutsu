# Adverbs on slices of a shaped hash

`:exists`, `:delete`, `:kv`, `:p`, `:k`, `:v` and their negations work on
`%h{"a","b";1}` and `%h{*;1}` of a `my %h{Str;Int}`. `:exists` and `:delete`
died with a type error, the others gave nothing (#23516).
