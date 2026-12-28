When a block ends in `%h{$key} = 42`, mutsu reuses the string key of
the store to return the element. This avoids a second warning for
`%h{Any}` and returns the right element even when the key's `.Str`
changes on each call (#24736).
