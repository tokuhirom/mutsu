# `.first`, `.sort`, `.max` and `.min` with a block, and `so @a.grep({ ... })`,
# in a compiled body (ADR-22989): the block runs per element without a closure.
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

class M {
    has @.l is rw;
    method first-over($k)  { @!l.first({ $_ > $k }) }
    method first-star($k)  { @!l.first(* > $k) }
    method first-pointy()  { my $x = @!l.first(-> $v { $v %% 2 }); $x }
    method first-if($k)    { if @!l.first({ $_ > $k }) { 'yes' } else { 'no' } }
    method first-own()     { my $x = @!l.first({ $_ > 1 }); $x = 99; @!l.join(',') }
    method largest()       { @!l.max({ -$_ }) }
    method smallest()      { @!l.min({ -$_ }) }
    method nearest($k)     { my $x = @!l.min({ ($_ - $k) * ($_ - $k) }); $x }
    method down()          { my @s = @!l.sort({ -$_ }); @s.join(',') }
    method down-star()     { my @s = @!l.sort(-*); @s.join(',') }
    method down-joined()   { @!l.sort({ -$_ }).join(',') }
    method by-rest($k)     { my @s = @!l.sort({ $_ % $k }); @s.join(',') }
    method sorted-own()    { my @s = @!l.sort({ -$_ }); @s[0] = 99; @!l.join(',') }
    method any-over($k)    { so @!l.grep({ $_ > $k }) }
    method any-q($k)       { ?@!l.grep(* > $k) }
    method any-map()       { so @!l.map({ $_ > 100 }) }
    method written()       { @!l.first({ $_ > 1 })++; @!l.join(',') }
}

my $m = M.new(l => [3, 1, 4, 1, 5]);
for ^300 {
    $m.first-over(3); $m.first-star(3); $m.first-pointy; $m.first-if(3);
    $m.first-own; $m.largest; $m.smallest; $m.nearest(3); $m.down;
    $m.down-star; $m.down-joined; $m.by-rest(3); $m.sorted-own;
    $m.any-over(3); $m.any-q(3); $m.any-map;
}

check $m.first-over(3), 4, '.first({ ... })';
check $m.first-over(9), Nil, 'and nothing found';
check $m.first-star(0), 3, '.first(* > $k)';
check $m.first-star(9), Nil, 'and nothing found';
check $m.first-pointy, 4, '.first(-> $v { ... }) into a variable';
check $m.first-if(4), 'yes', '.first as a condition';
check $m.first-if(5), 'no', 'which is false for nothing found';
check $m.first-own, '3,1,4,1,5', 'the variable is not the element';
check $m.largest, 1, '.max by a key';
check $m.smallest, 5, '.min by a key';
check $m.nearest(3), 3, '.min with a variable of the method';
check $m.nearest(100), 5, 'and another value of it';
check $m.down, '5,4,3,1,1', '.sort by a key';
check $m.down-star, '5,4,3,1,1', '.sort(-*)';
check $m.down-joined, '5,4,3,1,1', '.sort(...).join';
check $m.by-rest(2), '4,3,1,1,5', '.sort keeps the order of equal keys';
check $m.by-rest(3), '3,1,4,1,5', 'so does another key';
check $m.sorted-own, '3,1,4,1,5', 'the sorted array has its own elements';
check $m.any-over(4), True, 'so .grep';
check $m.any-over(5), False, 'and nothing found';
check $m.any-q(4), True, '? .grep';
check $m.any-map, True, 'so .map counts the results, not what they are';

class T {
    has @.l;
    method most()  { @!l.max({ $_ * $_ }) }
    method least() { @!l.min({ $_ * $_ }) }
}
my $t = T.new(l => [1, -1, 2, -2]);
$t.most, $t.least for ^60;
check $t.most, 2, '.max gives the first of equal ones';
check $t.least, 1, '.min too';

my $empty = M.new(l => []);
check $empty.first-pointy.defined, False, '.first of nothing';
check $empty.largest, -Inf, '.max of nothing';
check $empty.smallest, Inf, '.min of nothing';
check $empty.down, '', '.sort of nothing';
check $empty.any-over(1), False, 'so .grep of nothing';

class S {
    has @.l;
    method by-text() { my @s = @!l.sort({ $_ ~ 'x' }); @s.join(',') }
    method last()    { @!l.max({ $_ ~ 'x' }) }
    method is-fig()  { @!l.first({ $_ eq 'fig' }) }
}
my $w = S.new(l => ['pear', 'fig', 'apple']);
$w.by-text, $w.last, $w.is-fig for ^60;
check $w.by-text, 'apple,fig,pear', 'text keys';
check $w.last, 'pear', 'the greatest text';
check $w.is-fig, 'fig', 'the first equal text';

my $f = M.new(l => [2.5e0, 1, 3/2]);
check $f.down, '2.5,1.5,1', 'keys of several numeric kinds';
check $f.largest, 1, 'and their extremum';

check $m.written, "4,1,4,1,5", 'a result that is modified is the element';

say "1..$n";
exit $failed ?? 1 !! 0;
