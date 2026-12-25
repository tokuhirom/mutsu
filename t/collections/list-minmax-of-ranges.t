use Test;

# A Range among the values of `min` and `max` is ordered as `cmp` orders it,
# not by its text.

plan 12;

is-deeply ([min] -5..43, -700), -700, 'a number below a range';
is-deeply ([max] -5..43, -700), -5..43, 'the range above it';
is-deeply ([min] 1..3, 1..2), 1..2, 'the same start: the earlier end';
is-deeply ([max] 1..3, 1..2), 1..3, '... and the later one';
is-deeply ([max] 10..11, 9..100), 10..11, 'by the start, as numbers';
is-deeply ([min] 1^..3, 1..3), 1..3, 'an excluded start is later';
is-deeply ([max] 1..^3, 1..3), 1..3, 'an excluded end is earlier';
is-deeply ([max] 1..2, 5), 5, 'a number above a range';
is-deeply ((1..3) min -5), -5, 'the infix';
is-deeply ((1..3) max 2), 2, '... max';
is-deeply (1..3, 0..9, 2..2).min, 0..9, 'the method';
is-deeply (1..3, 0..9, 2..2).max, 2..2, '... .max';
