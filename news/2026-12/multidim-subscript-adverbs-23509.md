# Multi-dimensional subscripts leave missing levels alone

`@a[0,5;1].raku` grew `@a` by the missing row; reading a slice no longer changes
the array. Below a level that does not exist, a slice answers one `Any` per
selected leaf (`%h{"z";"b","c"}` is `(Any, Any)`), and `:!k`, `:!v`, `:!kv` and
`:!p` report `Any` for it instead of `Nil`.

`%h{||@path}` takes `:exists`, `:k`, `:v`, `:kv` and `:p`. Before 6.e, `||@keys`
in a subscript is a slip, as in Rakudo, so `%h{||@keys}` is a plain slice there.
`@a[|@i]:exists` answers for every index; it always said `False`. `%h{**}` is a
`Seq` of the values.
