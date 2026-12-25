use Test;

# A callback that ends by storing into an outer variable answers that
# variable's container. A loop that keeps every call's result keeps the
# values, not one container as many times.

plan 17;

my $k = 0;

is (1, 2, 3).map(-> $x where *.defined { $k = $x }).join(','), '1,2,3', '.map: a constrained parameter';
is ((1, 4), (2, 5)).map(-> ($a, $b) { $k = $a + $b }).join(','), '5,7', '... a destructuring one';
is (1, 2, 3).map(-> $x is copy { $k = $x }).join(','), '1,2,3', '... is copy';
is (1, 2, 3).map(-> $x, $y? { $k = $x }).join(','), '1,3', '... an optional one';
is (1, 2, 3).map(-> *@x { $k = @x[0] }).join(','), '1,2,3', '... a slurpy one';
is ((1, 2), (3, 4)).map(-> ($a, $b) { $k = $a }).join(','), '1,3', '... of a list of lists';

$k = 1;
is (1, 2, 3).map(-> $x where *.defined { $k += $x }).join(','), '2,4,7', '... a running total';
my @a = 1, 2, 3;
is @a.map(-> $x where *.defined { $k = $x }).join(','), '1,2,3', '... over an array';
is @a.map(-> $x is rw { $k = $x }).join(','), '1,2,3', '... is rw';

is (3, 1, 2).sort(-> $x where *.defined { $k = $x }).join(','), '1,2,3', '.sort by such a key';
is (3, 1, 2).sort(-> $x is copy { $k = -$x }).join(','), '3,2,1', '... is copy';
is (1, 2, 3)>>.&({ $k = $_ }).join(','), '1,2,3', '>>.& with a block';
is (1, 2, 3)>>.&(-> $x { $k = $x * 2 }).join(','), '2,4,6', '>>.& with a pointy block';
is (1, 2, 3).categorize({ $k = $_ }).sort.map(*.key).join(','), '1,2,3', '.categorize';
is categorize({ $k = $_ }, 1, 2, 3).elems, 3, 'categorize';
is (1, 2, 3).categorize({ $k = $_ }, :as({ $k = $_ * 2 })).sort.map(*.value.join).join(','), '2,4,6', '... :as';

$_ = 8 for (1,).map(-> $x where *.defined { $k });
is $k, 8, 'a block that only reads the variable still hands out its container';
