# `.sort` propagates an exception from its comparator

`.sort` and `sort` used to swallow an exception thrown by the comparator, the
key extractor, a key method, or the `Str` that a default-order sort dispatches
to. The sort then finished as if that call had answered `Nil`:

```raku
my @x = (3, 1, 2).sort({ die "x" });   # mutsu: no error; rakudo: dies with "x"
```

The first failing call now ends the sort, and its exception propagates, as in
rakudo. Since ADR-19969, an outer `CATCH` runs at the throw site, so a
`return` in that `CATCH` now reaches its routine as well (#20094).

All the sort paths propagate the error:

- the comparator merge sort
- the Schwartzian key paths
- `:k`
- the batched key `.map`
- the `Array` sort that hands out element containers

Once a comparison fails, the sort makes no further calls.
