use Test;

plan 14;

# An `Array` with a lazy tail (ADR-19760) reifies only what a numeric index
# needs, and zips/crosses/round-robins by its elements (#20142, the
# Math::Sequences OEIS regression). Each answer below is rakudo 2026.11's.

{
    my @b = 1..*;
    is @b[1.5], 2, 'a Rat index truncates and reifies only its prefix';
    is @b[2.9e0], 3, 'a Num index truncates too';
    is @b[-0.5], 1, 'a Rat index truncating to 0 reads the first element';
    ok @b[-1.5] ~~ Failure, 'a negative Rat index fails without forcing';
    my $i = -1;
    ok @b[$i] ~~ Failure, 'a negative Int index fails without forcing';
}

# A generator reading its own array at a Rat index (Math::Sequences A002083).
{
    our @a = 1, 1, 1, -> $a1 {
        (state $n = 3)++;
        $n %% 2 ?? 2 * $a1 !! 2 * $a1 - @a[($n - 1) / 2 - 1]
    } ... *;
    is-deeply @a[^10], (1, 1, 1, 2, 3, 6, 11, 22, 42, 84),
        'a self-referential generator indexes itself by a Rat';
}

my @b = 2, 2, -> $a, $b { 2 * $a + 2 * $b } ... *;

is-deeply (@b Z/ (0..*).map(* + 1))[^4], (2.0, 1.0, <8/3>, 5.0),
    'Z/ of a lazy array and a lazy map (Math::Sequences A002531)';
is-deeply (@b Z (0..*))[^3], ((2, 0), (2, 1), (8, 2)),
    'Z of a lazy array and an infinite range';
is-deeply (@b Z 1, 2, 3), ((2, 1), (2, 2), (8, 3)),
    'Z of a lazy array and a finite list stops at the finite one';
is-deeply (@b X 1, 2)[^3], ((2, 1), (2, 2), (2, 1)),
    'X of a lazy array';
is-deeply zip(@b, 1..3), ((2, 1), (2, 2), (8, 3)).Seq,
    'zip() of a lazy array and a finite range';
is-deeply zip(@b, (0..*)).head(2), ((2, 0), (2, 1)).Seq,
    'zip() of a lazy array and an infinite range';
is-deeply roundrobin(@b, (5, 6)).head(3), ((2, 5), (2, 6), (8,)).Seq,
    'roundrobin() of a lazy array';

my @lz = lazy 1, 2, 3;
is-deeply (@lz Z 4, 5, 6), ((1, 4), (2, 5), (3, 6)), 'Z of a finite lazy array';
