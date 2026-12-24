# Multi-dimensional subscripts refuse the adverbs Rakudo refuses

`@a[0;1]:k:v` and `%h{"a";"b"}:k` now die with `X::Multi::NoMatch`, and in 6.e
the combinations with no answer (`:k:v`, `:exists:k`, `:!exists:kv`, ...) die
with `X::Adverb`. A false adverb beside another one is dropped there.

A dimension that lands on a value that is no container follows Rakudo too:
`%h{"i";"y"}` over an Int, a List or an Array is the Failure "Type Int does not
support associative indexing.", an object answers with its own `AT-KEY`, and
`@m[1;0]` over a plain value or a hash is that value, for `:exists` and for
stores as well. A store below such a value used to be lost silently.

`%h{**}` is the hyperslice in 6.e only; before, `**` is a key.
