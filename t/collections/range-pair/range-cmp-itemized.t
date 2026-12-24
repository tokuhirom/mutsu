use Test;

# `cmp` and its relatives on a Range held in a `$` variable (#23704).

plan 9;

my $r = 5..^10;
my $l = (5, 6, 7, 8, 9, 10);
is $r cmp $l, Less, 'a Range and a longer List';
is $l cmp $r, More, 'the other way around';
is $r cmp (5, 6, 7, 8, 9), Same, 'a List of the same elements';
is $r cmp (5..^10), Same, 'the same Range';
is $r cmp (5..9), More, 'a Range that includes its end';

my $s = 1..3;
ok $s before (1, 2, 4), 'before';
ok $s after (1, 2), 'after';
is ($s, 1) cmp ($s, 2), Less, 'as an element of a List';
is ((1, 3), $s, (1, 1)).sort.map(*.join), '11 123 13', 'sort';
