# `@a[0, 1]`, `@a[1 .. 3]`, `@a[1 .. *]` read by the next op, and
# `my ($x, $y) = @a`, in a compiled body (ADR-22989). The list they make holds
# values; a slice that is kept as it is still holds the elements' containers.
#
# `use Test` turns the direct sub call of a compiled body off, so this file
# prints its own TAP.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

class Item { has $.v }

class M {
    has @.l is rw;
    method two()        { my ($a, $b) = @!l; "$a-$b" }
    method two-of(@x)   { my ($a, $b) = @x; "$a-$b" }
    method missing(@x)  { my ($a, $b) = @x; $b.defined }
    method swapped()    { my ($a, $b) = @!l[1, 0]; "$a-$b" }
    method own()        { my ($a, $b) = @!l; $a = 99; @!l[0] }
    method own-slice()  { my ($a, $b) = @!l[0, 1]; $a = 99; @!l[0] }
    method some($i, $j) { my @s = @!l[$i, $j]; @s.join(',') }
    method part($i, $j) { my @s = @!l[$i .. $j]; @s.join(',') }
    method part-n($i, $j) { my @s = @!l[$i .. $j]; @s.elems }
    method some-n($i, $j) { my @s = @!l[$i, $j]; @s.elems }
    method upto($k)     { my @s = @!l[^$k]; @s.join(',') }
    method excl($k)     { my @s = @!l[0 ..^ $k]; @s.join(',') }
    method rest($k)     { my @s = @!l[$k .. *]; @s.join(',') }
    method copy()       { my @s = @!l[0, 1]; @s[0] = 99; @!l[0] }
    method grown()      { my @s = @!l[0, 1]; @s.push(7); @s.join(',') ~ '|' ~ @!l.elems }
    method total()      { [+] @!l[0, 1] }
    method sums()       { @!l[1 .. *].sum }
    method count($k)    { @!l[$k .. *].elems }
    method largest()    { @!l[0, 1].max }
    method joined()     { @!l[0, 1].join('+') }
    method kept()       { my $s = @!l[0, 1]; $s[0]++; @!l[0] }
    method one($i)      { my @s = @!l[$i]; @s.join(',') }
}

my $m = M.new(l => [1, 2, 3, 4]);
for ^60 {
    $m.two; $m.two-of([5, 6]); $m.missing([1, 2]); $m.swapped; $m.own;
    $m.own-slice; $m.some(0, 2); $m.part(1, 2); $m.part-n(1, 2); $m.some-n(1, 2); $m.upto(2); $m.excl(2);
    $m.rest(1); $m.copy; $m.grown; $m.total; $m.sums; $m.count(1);
    $m.largest; $m.joined; $m.one(1);
}

check $m.two, '1-2', 'an array into two variables';
check $m.two-of([5, 6, 7]), '5-6', 'a parameter array into two variables';
check $m.two-of((5, 6)), '5-6', 'a List into two variables';
check $m.missing([1]), False, 'an array that is too short';
check $m.missing([1, 2]), True, 'and one that is not';
check $m.swapped, '2-1', 'a slice into two variables';
check $m.own, 1, 'the variables do not share the array elements';
check $m.own-slice, 1, 'nor the elements of a slice';
check $m.some(3, 0), '4,1', 'two positions';
check $m.some(0, 0), '1,1', 'one position twice';
check $m.part(1, 3), '2,3,4', 'a range';
check $m.part(2, 1), '', 'an empty range';
check $m.part-n(0, 9), 10, 'a range past the end selects missing elements';
check $m.upto(3), '1,2,3', '^$k';
check $m.upto(0), '', '^0';
check $m.excl(2), '1,2', '0 ..^ $k';
check $m.rest(2), '3,4', '$k .. *';
check $m.rest(4), '', '$k .. * at the end';
check $m.copy, 1, 'the new array has its own elements';
check $m.grown, '1,2,7|4', 'and its own length';
check $m.total, 3, '[+] of a slice';
check $m.sums, 9, '.sum of a slice';
check $m.count(3), 1, '.elems of a slice';
check $m.count(4), 0, '.elems of an empty slice';
check $m.largest, 2, '.max of a slice';
check $m.joined, '1+2', '.join of a slice';
check $m.one(2), '3', 'one position is an element';
check $m.kept, 2, 'a slice that is kept holds the containers';

my $o = M.new(l => [Item.new(v => 1), Item.new(v => 2)]);
class P {
    has @.l;
    method first-v() { my ($a, $b) = @!l; $a.v + $b.v }
    method slice-v() { my @s = @!l[0, 1]; @s[0].v + @s[1].v }
}
my $p = P.new(l => $o.l);
$p.first-v, $p.slice-v for ^60;
check $p.first-v, 3, 'objects into two variables';
check $p.slice-v, 3, 'a slice of objects';

my $s = M.new(l => ['a', 'b', 'c']);
check $s.two, 'a-b', 'strings into two variables';
check $s.rest(1), 'b,c', 'a slice of strings';
check (try $m.part(-1, 1)) // 'died', 'died', 'a negative position dies';
check $m.some-n(0, 9), 2, 'a missing element';

say "1..$n";
exit $failed ?? 1 !! 0;
