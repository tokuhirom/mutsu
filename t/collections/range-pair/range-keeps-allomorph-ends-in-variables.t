use Test;

# A range keeps an allomorph it was written with wherever it is stored.

plan 8;

my $range = <1>..<3>;
isa-ok $range.min, IntStr, 'the start, from a scalar';
isa-ok $range.max, IntStr, 'the end, from a scalar';
is $range.raku, (<1>..<3>).raku, '.raku';
is-deeply $range.list, (1, 2, 3), 'the elements are plain numbers';

my @ranges = $range, ^<5>;
isa-ok @ranges[0].min, IntStr, 'an array element';
isa-ok @ranges[1].max, IntStr, '^<5> as an array element';

my %by-name = r => $range;
isa-ok %by-name<r>.max, IntStr, 'a hash value';

is-deeply ($(<42.0>..<42.0>), $(<42e0>..<42e0>)).minmax.bounds.map(*.^name).List, <RatStr NumStr>, '.minmax of ranges in items';
