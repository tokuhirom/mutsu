# A Range element with an object endpoint gists it inside a list

Since #20925, `(^$l).gist` renders a user-object endpoint through its `.raku`:
`0..^EC.new(n => 2)`. Inside a list, array, hash or pair, the same Range still
printed the endpoint as `EC<19>`. Three probes decide whether a collection's gist
needs method dispatch: `gist_route` for the native `.gist` row,
`collection_contains_instance` for the dispatch renderer, and
`element_needs_method_dispatch_seen` for `say`/`note`. None of them looked
inside a Range's endpoints. All three now do, so `say [9, ^$l]` prints
`[9 0..^EC.new(n => 2)]`, as raku does. Ranges with plain endpoints keep the
pure rendering.
