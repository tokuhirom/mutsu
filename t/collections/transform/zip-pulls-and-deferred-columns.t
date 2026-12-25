use Test;

# `Z` and `zip` read every column once in each round, also in the round that
# ends the zip; and a finite `.map` beside an endless list is a full column.

plan 24;

my ($a, $b, $c);
sub source($i, $n) {
    (1..$n).Seq.map({ $i == 0 ?? $a++ !! $i == 1 ?? $b++ !! $c++; $_ })
}
sub pulls(&zip) {
    $a = $b = $c = 0;
    my $rows = zip().List.elems;
    "$rows: $a $b $c"
}

for (Inf, 2, Inf), '2: 3 2 3',
    (2, Inf, Inf), '2: 2 3 3',
    (Inf, Inf, 2), '2: 3 3 2',
    (0, Inf, Inf), '0: 0 1 1' -> ($x, $y, $z), $expected {
    is pulls({ zip source(0, $x), source(1, $y), source(2, $z) }), $expected, "zip $x $y $z";
    is pulls({ source(0, $x) Z source(1, $y) Z source(2, $z) }), $expected, "Z $x $y $z";
    is pulls({ source(0, $x) Z+ source(1, $y) Z+ source(2, $z) }), $expected, "Z+ $x $y $z";
}

sub mapped($n) { (1..$n).Seq.map({ $_ }) }
is-deeply zip(mapped(2), mapped(Inf)).List, ((1, 1), (2, 2)), 'zip of a finite and an endless .map';
is-deeply zip(mapped(Inf), mapped(2)).List, ((1, 1), (2, 2)), 'the same with the columns swapped';
is-deeply zip(mapped(2), 1..*).List, ((1, 1), (2, 2)), 'zip of a .map and an endless Range';

# A Set in a `$` variable is one item of its column; a bare one is its pairs.
my $set = set(7);
is-deeply ($set Z (7, 8)).List, ((set(7), 7),), 'a Set in a $ on the left of Z';
is-deeply ((7, 8) Z $set).List, ((7, set(7)),), 'a Set in a $ on the right of Z';
is-deeply ($set Z $set Z 1).List, ((set(7), set(7), 1),), 'in a chain of Z';
my $bound := set(7);
is-deeply ($bound Z (7, 8)).List, (((7 => True), 7),), 'a Set bound to a $ is its pairs';
is-deeply zip($set, (7, 8)).List, ((set(7), 7),), 'a Set in a $ is one item to zip';
is-deeply zip($set, 1..*).List, ((set(7), 1),), 'also beside an endless column';
is-deeply zip($bound, (7, 8)).List, (((7 => True), 7),), 'a bound one is its pairs to zip';
is-deeply zip(set(7), (7, 8)).List, (((7 => True), 7),), 'and so is a bare one';
is-deeply (for ^3 { zip($set, (7, 8)).List }).List, ((set(7), 7),) xx 3, 'the same in a loop';
