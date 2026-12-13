# A whatever slice with one element still answers a list

`%h{*}:k`, `:p`, `:k:delete` and their array forms (`@a[*]:k`) returned the
bare key or pair when the container held a single element: `%h{*}:k` of
`{baz => 1}` was `"baz"` instead of `("baz",)`. A whatever subscript is a slice
of every element, so the adverbs now always produce a list, as rakudo does.
Binding the result to an `@` variable (`my @names := %h{*}:k:delete`, as
Trait::Traced's routine tracing does) no longer dies with a Positional type
check.
