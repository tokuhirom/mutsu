use Test;
plan 16;

# `cmp` puts NaN after every other number; so do the routines that order lists.

is (1, NaN).max, NaN, '.max, NaN last';
is (NaN, 1).max, NaN, '.max, NaN first';
is (NaN, 1).min, 1, '.min, NaN first';
is (1, NaN).min, 1, '.min, NaN last';
is (1 max NaN), NaN, 'infix max';
is (NaN min 1), 1, 'infix min';
is ([max] 1, NaN, 3), NaN, '[max]';
is ([min] NaN, 3, 1), 1, '[min]';
is (NaN, 1/3).min, 1/3, 'a Rat';
is (NaN, 10**30).max, NaN, 'a big Int';
is (NaN, 1).minmax.raku, '1..NaN', '.minmax';
is (1 minmax NaN).raku, '1..NaN', 'infix minmax';
is (3, NaN, 1, 2).sort.raku, (1, 2, 3, NaN).Seq.raku, '.sort of Ints';
is (NaN, -Inf, Inf, 0.5, 1).sort.raku, (-Inf, 0.5, 1, Inf, NaN).Seq.raku, '.sort of a mix';
is <3 1 2>.sort({ $_ == 1 ?? NaN !! +$_ }).join(' '), '2 3 1', '.sort with a mapper';
is ((1, NaN), (1, 2)).sort.join('|'), '1 2|1 NaN', 'a list of lists';
