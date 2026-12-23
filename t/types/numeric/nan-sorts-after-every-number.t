use Test;

# `cmp` puts NaN after every other number, Inf included, and the routines that
# order a list agree with it (#23280).

plan 22;

is-deeply (NaN, 1).sort.gist, '(1 NaN)', '.sort';
is (3, NaN, 1.5, 2, NaN, Inf, -Inf, 0).sort.gist, '(-Inf 0 1.5 2 3 Inf NaN NaN)', '.sort orders the rest';
is (NaN, 2**70, 1/2).sort.gist, "(0.5 {2**70} NaN)", '.sort with a big Int and a Rat';
is (3, NaN, 1, 2).sort(-*).gist, '(3 2 1 NaN)', '.sort by a key';
is (NaN, 3, 1).sort(:k).gist, '(2 1 0)', '.sort(:k)';
is (3, NaN, 1, 2).sort({ $^a cmp $^b }).gist, '(1 2 3 NaN)', '.sort with a comparator';

is (1, NaN).max, NaN, '.max, NaN last';
is (NaN, 1).max, NaN, '.max, NaN first';
is (1, NaN).min, 1, '.min, NaN last';
is (NaN, 1).min, 1, '.min, NaN first';
is (3, NaN, 1, 2).max(-*), NaN, '.max by a key';
is (3, NaN, 1, 2).min(-*), 3, '.min by a key';
is-deeply (3, NaN, 1).max(:k).List, (1,), '.max(:k) names the NaN alone';

is max(1, NaN), NaN, 'max';
is min(NaN, 1), 1, 'min';
is (1 max NaN), NaN, 'infix max';
is (NaN min 1), 1, 'infix min';
is ([max] 1, NaN, 2), NaN, '[max]';
is ([min] NaN, 1, 2), 1, '[min]';

is ((1, NaN).minmax, (NaN, 1).minmax, (NaN minmax 1)).gist, '(1..NaN 1..NaN 1..NaN)', 'minmax';
is-deeply ((NaN, 1/2) <<cmp>> (1, NaN)).List, (More, Less), 'a hyper cmp';
is-deeply (NaN cmp True, True cmp NaN), (More, Less), 'cmp with a Bool';
