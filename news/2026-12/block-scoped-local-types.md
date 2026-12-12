# An inner untyped redeclaration no longer inherits an outer native type

The compiler's map of declared variable types (`local_types`) was flat per
chunk, so an outer `my int $x` kept its native type for an inner
`{ my $x = ... }`: the inner `$x + 1` wrapped as native `int` arithmetic and
`nqp::iscont_i($x)` answered 1.

```raku
use nqp;
my int $x = 1;
{ my $x = 9223372036854775807; say $x + 1; say nqp::iscont_i($x) }
# 9223372036854775808 / 0 (was -9223372036854775808 / 1)
```

An untyped `my` declaration now drops the name's recorded type for the rest of
its scope, and each lexical block restores the enclosing scope's types when it
ends, so the outer variable keeps its type after the block (#21120).
