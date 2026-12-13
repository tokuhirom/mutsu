# A `Seq`'s `$` container belongs to the value, not to the sequence

Whether a statement sink pulls a `Seq` now depends only on the value being
sunk, as in rakudo: an item (`$`-held) handle is not sunk, a bare one is,
even when another handle of the same sequence sits in a scalar
(ADR-21448).

```raku
class K { has $.s }
my $s = (1, 2, 3).map({ say "pull $_"; $_ });
K.new(:$s).s;            # pulls, as rakudo does (was silent)
my $t = $s.item;         # no longer pulls the sequence (#21556)
for $s.item { .say }     # one iteration, with the Seq
```

A block that ends in `$x = ...` now yields the variable's container, so
`my @x = do { $a = [1, 2] }` gets one element and a sunk
`do { $s = SEQ }` leaves the sequence unpulled.
