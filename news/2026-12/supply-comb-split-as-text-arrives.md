# `Supply.comb` and `Supply.split` emit as the text arrives

```raku
my $s = Supplier.new;
$s.Supply.comb(2).tap({ .say });
$s.emit("abc");    # ab
$s.emit("d");      # cd
```

Both held all text back until the source was done. Each piece is now emitted
as soon as it is complete, `.comb(/regex/)` matches each string as it arrives,
and `.split` takes a list of needles and the adverbs `:v`, `:k`, `:kv` and
`:p`. The elements of `Supply.from-list` and the rows of `.zip` and
`.zip-latest` are items, as in Rakudo: `Supply.from-list((1,2),(3,4)).list` is
`($(1, 2), $(3, 4))` (#24837).
