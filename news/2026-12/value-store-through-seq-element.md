# `$seq[1].value = 8` writes through the Pair

Assigning through an accessor of an element of a `Seq` was refused although the
element itself is not assigned to:

```raku
my @a = 1..3;
my $p = @a.map({ 1 => $_ }).cache;
$p[1].value = 8;     # was: Cannot modify an immutable Pair (1 => 8)
say @a;              # [1 8 3]
```

The same goes for the elements of a `gather`, for `++` and for `+=`.
