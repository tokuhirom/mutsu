# `my $n = $OUTER::n` reads the variable around the sub

```raku
my $n = 5;
sub f { my $n = $OUTER::n; say $n }
f;   # 5, was (Any)
```

The initializer of a variable runs when the name already means the new
variable, so a sub found its own empty `$n` under `$OUTER::n`. Reads, writes
(`my $n = $OUTER::n++`), binds (`my $n := $OUTER::n`), `OUTERS::`, `UNIT::` and
`OUTER::<$n>` now reach the outer variable, for arrays and hashes too, and also
in a loop body that declares the name further down (#26091).
