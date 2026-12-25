# The list of a live supply or a channel is read as its values come

`$supplier.Supply.list` waited for the supply to be done before it returned,
so a program that emitted afterwards never got that far. `.list`, `.Seq` and
`.iterator` of a `Supplier`'s supply now return at once and wait only for the
element that is asked for:

```raku
my $s = Supplier.new;
my $l = $s.Supply.list;
$s.emit(1);
say $l[0];        # 1
```

`$supply.Array` waits for the end, where it answered an empty array.
`.iterator` on a list that waits for its values (`$channel.list`) pulled
nothing, and `my @l := $channel.list` read the list to its end; both now read
one element at a time.
