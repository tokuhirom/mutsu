use Test;

# A loop over `int` variables may run in a loop kernel (#8819): `int`
# arithmetic wraps at 64 bits and an `int` / `int64` slot may be stored into.
# Every shape must leave what the generic path leaves, including the ones a
# kernel must refuse: the narrow widths, a non-Int store.

plan 9;

sub count() {
    my int $i = 0;
    my int $n = 300000;
    while $i < $n { $i = $i + 1 }
    $i
}
is count(), 300000, 'counting an int up to a bound';

sub add-wraps() {
    my int $x = 9223372036854775000;
    my int $n = 0;
    while $n < 2000 { $x = $x + 1; $n = $n + 1 }
    $x
}
is add-wraps(), -9223372036854774616, 'int + wraps at 64 bits';

sub sub-wraps() {
    my int $x = -9223372036854775000;
    my int $n = 0;
    while $n < 2000 { $x = $x - 1; $n = $n + 1 }
    $x
}
is sub-wraps(), 9223372036854774616, 'int - wraps at 64 bits';

sub mul-wraps() {
    my int $x = 3;
    my int $n = 0;
    while $n < 2000 { $x = $x * 3; $n = $n + 1 }
    $x
}
is mul-wraps(), 1278644150515887811, 'int * wraps at 64 bits';

sub wide() {
    my int64 $s = 0;
    my int $i = 0;
    while $i < 5000 { $s = $s + $i; $i = $i + 1 }
    $s
}
is wide(), 12497500, 'an int64 accumulator';

sub narrow() {
    my int8 $x = 0;
    my int $n = 0;
    while $n < 3000 { $x = $x + 1; $n = $n + 1 }
    $x
}
is narrow(), -72, 'an int8 store still wraps at 8 bits';

sub into-untyped() {
    my $x = 0;
    my int $n = 0;
    while $n < 3000 { $x = $x + 9223372036854775000; $n = $n + 1 }
    $x
}
is into-untyped(), 27670116110564325000000, 'an untyped accumulator still promotes to a big Int';

sub rat-store() {
    my int $x = 0;
    my int $n = 0;
    while $n < 3000 { $x = $x + 1.5; $n = $n + 1 }
    CATCH { default { return 'died' } }
    'lived'
}
is rat-store(), 'died', 'storing a Rat into an int still fails';

sub nested() {
    my int $total = 0;
    my int $i = 0;
    while $i < 300 {
        my int $j = 0;
        while $j < 300 { $total = $total + $i * $j; $j = $j + 1 }
        $i = $i + 1
    }
    $total
}
is nested(), 2011522500, 'nested int loops';
