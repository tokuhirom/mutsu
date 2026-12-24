use Test;

# `and`/`or`/`xor`/`andthen`/`orelse`/`notandthen` are looser than `?? !!`,
# on both sides of the conditional (#23526).

plan 29;

is (1 xor 0 ?? 6 !! 0), 1, 'xor before a conditional';
is (4 xor 0 ?? 6 !! 0), 4, 'xor keeps its left operand';
is (0 xor 1 ?? 6 !! 5), 6, 'xor takes the conditional on its right';
is (1 xor 0 ?? 6 !! 0 xor 0), 1, 'xor on both sides';
is-deeply (1 ?? 2 !! 0 xor 3), Nil, 'xor after a conditional';

is (0 or 0 and 5 ?? 6 !! 7), 0, 'and under or, before a conditional';
is (0 or 5 and 0 ?? 6 !! 7), 7, 'and is looser than the conditional';
is (1 ?? 2 !! 0 and 3), 3, 'and after a conditional';
is (1 ?? 2 !! 0 or 3), 2, 'or after a conditional that is true';
is (0 ?? 2 !! 0 or 3), 3, 'or after a conditional that is false';
is (0 ?? 4 !! 0 ?? 5 !! 0 or 8), 8, 'or after a nested conditional';
is-deeply (1 ?? 2 !! 3 andthen $_ + 1), 3, 'andthen after a conditional';

my $x;
($x = 0 ?? 1 !! 0 or 5);
is $x, 0, 'an assigned conditional ends before or';
my ($p, $q) = 1, 2;
(1 ?? $p !! $q = 7 or 9);
is $p, 7, 'an assignment to a conditional ends before or';

is do { 1 xor 0 ?? 6 !! 0 }, 1, 'as the statement of a block';
is "{1 xor 0 ?? 6 !! 0}", '1', 'interpolated';
is (1 && 0 ?? 6 !! 7), 7, 'the tight operators still belong to the condition';

my $a;
($a = 0 or 5);
is $a, 0, 'a parenthesized assignment ends before or';
is ($a = 0 or 5), 5, 'and the parentheses give the result of or';
($a = 1 and 5);
is $a, 1, 'a parenthesized assignment ends before and';
($a += 1 and 5);
is $a, 2, 'a compound assignment ends before and';
my $b = 0;
if ($b = 0 xor 5) { }
is $b, 0, 'an assignment in a condition ends before xor';
my ($c, $d);
($c = $d = 0 or 5);
is "$c $d", '0 0', 'chained assignments end before or';
my @e;
(@e = 1, 2 and 5);
is-deeply @e, [1, 2], 'a list assignment ends before and';

is (my $f = 0 or 5), 5, 'a declaration in parentheses is the left operand of or';
is $f, 0, 'and its variable keeps the assigned value';
if (my $g = 3 and 5) { is $g, 3, 'a declaration in a condition' }

my $h = 1, my $i = 2 and 3;
is "$h $i", '1 2', 'and after a list of declarations';
(my $j := 0 or 5);
is $j, 0, 'a bound declaration ends before or';
