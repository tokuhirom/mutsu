# `sort` with a Callable and separate values is an ambiguous call

The `sort` listop has four candidates: `(&by, @values)`, `(&by, +values)`,
`(@values)` and `(+values)`. A Callable followed by exactly one Positional
binds `(&by, @values)`, so the Callable is the comparator. Any other call that
starts with a Callable binds `(&by, +values)` and `(+values)` equally well.
Rakudo reports that as `X::Multi::Ambiguous`. mutsu took the Callable as the
comparator and sorted (#20113).

```raku
say sort { $_ }, (3, 1, 2);   # (1 2 3)
say sort { $_ }, 3, 1, 2;     # Ambiguous call to 'sort(Block, Int, Int, Int)'; these signatures all match:
                              #   (&by, +values, *%_) from SETTING::src/core.c/Any-iterable-methods.rakumod line 1701
                              #   (+values, *%_) from SETTING::src/core.c/Any-iterable-methods.rakumod line 1703
```

The message names the call and the two tied candidates, as rakudo declares
them.
