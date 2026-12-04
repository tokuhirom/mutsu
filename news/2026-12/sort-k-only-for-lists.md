# `.sort(:k)` returns indices only for lists, arrays and sequences

`:k` asks `sort` for the sorted indices instead of the values. In rakudo only
`List.sort` and `Seq.sort` take it. A Range, a Hash, a Set, a Bag or a Str
sorts through `Any.sort`, which ignores the named argument (#20219). mutsu
honoured `:k` for every receiver, so a Range answered with indices:

```raku
say (1..3).sort(:k);          # (1 2 3)   -- was (0 1 2)
say %(a => 1).sort(:k);       # (a => 1)  -- was (0)
say (1, 3, 2).sort(:k);       # (0 2 1)   -- unchanged
say sort((1..3), :k);         # (1 2 3)   -- was (0 1 2)
```

The sort routine now drops `:k` when the receiver is not a list, array or
sequence. The `sort(...)` sub applies the same rule as rakudo's
`sort(+values)`: a single argument that is not a list sorts as itself, so its
`:k` is ignored; several arguments form a List, which honours it.
