# Interpolating an unpulled `Seq.new($iterator)` renders its elements

`"[$s]"` on a `Seq` whose source had not been pulled yet rendered `[]`, while
`~$s` and `$s.Str` rendered the elements:

```raku
class C does Iterator { has $.p is rw = 0; method pull-one { ++$!p > 3 ?? IterationEnd !! $!p } }
my $s = Seq.new(C.new); say "[$s]";   # [1 2 3], was []
```

Interpolation only ran the `.map`/`.grep` reify before the pure renderer. It
now shares the `~` operand coercion's guard (`reify_unpulled_seq_for_str`),
which reifies without consuming, as rakudo's `Seq.Str` is `self.cache.Str`
(#21576).
