use Test;

# `my ($a, $b) = f()`: the targets get their elements whatever list f returns.

plan 19;

sub pair() { return (1, 'a') }
sub f() { my ($a, $b) = pair(); [$a, $b] }
is-deeply f(), [1,'a'], 'a List';
sub f2(@x) { my ($a, $b) = @x; $a = 9; [$a, $b, @x[0]] }
is-deeply f2([1,2]), [9,2,1], 'an Array: a copy';
sub f3() { my ($a, $b) = 'p q'.words; "$a$b" }
is-deeply f3(), 'pq', 'a Seq';
sub f4() { my ($a, $b) = pair()[0,]; [$a, $b.defined] }
is-deeply f4(), [1, False], 'too short';
sub f5() { my ($a, $b) = 1..5; [$a,$b] }
is-deeply f5(), [1,2], 'a Range';
sub f6() { my ($a, @r) = (1,2,3); [$a, @r.elems] }
is-deeply f6(), [1,2], 'a slurpy array';
sub f7() { my Int ($a, $b) = pair().map({ 3 }); [$a,$b] }
is-deeply f7(), [3,3], 'typed';
sub f8() { my ($a, $b) = ([1,2], {k => 1}); $a.push(3); [$a.elems, $b<k>] }
is-deeply f8(), [3,1], 'containers in a list';
sub lst(@a) { (@a, 1) }
sub f9() { my @s = 1,2; my ($a, $b) = lst(@s); $a.push(3); [@s.elems, $a.elems] }
is-deeply f9(), [3,3], 'an array element is shared';
sub f10() { my @o; for ^3 { my ($a, $b) = pair(); $b ~= $_; @o.push($b) ; { my ($a, $b) = (5, 6); @o.push($a) } }; @o }
is-deeply f10(), ['a0',5,'a1',5,'a2',5], 'nested, in a loop';
sub f11() { my ($a, $b) = f(); my &c = { $a }; $a = 7; c() }
is-deeply f11(), 7, 'captured target';
sub nx() { (Nil, 2) }
sub f13() { my ($a, $b) = nx(); [$a.^name, $b] }
is-deeply f13(), ['Any', 2], 'a Nil element';
sub f14() { my $r = 0; for ^3 { my ($a, $b) = $_ == 1 ?? <x y>.Seq !! pair(); $r ~= $b }; $r }
is-deeply f14(), '0aya', 'the general store between two fast ones';
sub f15() { my ($a, $b) = do { my ($c, $d) = pair(); ($d, $c) }; [$a,$b] }
is-deeply f15(), ['a',1], 'one in the value of another';
my ($p, $q) = pair(); is-deeply [$p,$q], [1,'a'], 'in the mainline';
sub f16() { my ($a, $b) = [1, 2, 3]; [$a, $b] }
is-deeply f16(), [1,2], 'longer than the targets';

sub f17($flag) {
    my $r = '';
    if $flag { my ($a, $b) = pair(); $r ~= $b }
    else     { my ($a, $b) = 'x y'.words; $r ~= $b }
    for ^2 { my ($c, $d) = pair(); $r ~= $c }
    $r;
}
is-deeply [f17(True), f17(False), f17(True)], ['a11', 'y11', 'a11'], 'several of them in one routine';

# A sub whose nested subs share a variable, called often enough from a callback
# for the call to skip its checks.
sub outer($n) {
    my $c = 0;
    my sub bump($k)  { $c = $c + $k }
    my sub twice($k) { bump($k); bump($k) }
    twice($n);
    $c;
}
my @r;
for ^8 -> $i { @r.push(outer($i)) }
is-deeply @r, [0, 2, 4 ... 14].Array, 'nested subs find the variables of their own call';

sub counts() { my $n = 0; if True { my $i = 0; while $i < 5 { $i++; $n = $n + $i } }; $n }
is counts(), 15, 'an increment of a variable of a branch';
