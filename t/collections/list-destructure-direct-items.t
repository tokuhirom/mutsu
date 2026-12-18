# A destructuring declaration whose RHS is a list of plain items (or a ternary
# of two such lists) assigns the items straight into its targets (#22591).
# Each case pins a semantic that lowering must keep.
use Test;

sub go($a, $b) { my ($x, $y) = ($a, $b); "$x $y" }
is go(1,2), "1 2", 'plain';
sub sw($a, $b) { my ($x, $y) = $a < $b ?? ($a, $b) !! ($b, $a); "$x $y" }
is sw(3,2), "2 3", 'ternary else';
is sw(1,2), "1 2", 'ternary then';
my ($p, $q) = (1, 2); is "$p $q", "1 2", 'top level';
my $r = do { my ($m, $n) = (5, 6) }; is $r.elems, 2, 'value used';
my @a = 7, 8; my ($i, $j) = (@a[1], @a[0]); is "$i $j", "8 7", 'index items';
my ($u, $v) = ($u, 1); ok !$u.defined, 'rhs sees new target';
my ($s1, $s2) = (1, |(2,3)); is $s2, 2, 'slip falls back';
my $calls = 0; sub c { $calls++; True }
my ($c1, $c2) = c() ?? (1, 2) !! (3, 4); is $calls, 1, 'cond once';
# 30975
my $arr = [1,2]; my ($x, $y) = ($arr, 1); $x.push(3); is $arr.elems, 3, 'same array';
my ($h, @rest) = (1, 2, 3); is @rest.elems, 2, 'slurpy array';
my Int ($ti, $tj) = (1, 2); is $tj, 2, 'typed';
my ($a1, $b1) = (1, 2, 3); is $b1, 2, 'extra items';
my ($a2, $b2) = (1,); ok !$b2.defined, 'short';
my ($k, $l) = ('a' => 1, 2); is $k.key, 'a', 'pair item';
my $n = 0; my ($e, $f) = ($n++, $n++); is "$e $f", "0 1", 'side effects order';
sub w { my ($p, $q) = (1, 2) } ; is w().elems, 2, 'as last value';
for ^3 { my ($m, $o) = ($_, $_ * 2); is $o, $m * 2, "loop $_" }

done-testing;
