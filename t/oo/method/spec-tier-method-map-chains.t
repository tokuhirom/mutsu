# `.map` and `.grep` with a `{ $_ }`, a WhateverCode or a pointy block, assigned
# to an array or followed by `.sum`, `.elems` or `.join`, in a compiled body
# (ADR-22989): the block runs per element with no closure and no Seq made, and
# nothing may tell.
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
    has @.l = 1, 2, 3;
    method topic($x)       { my @c = @!l.map({ $_ + $x }); @c }
    method star($x)        { my @c = @!l.map(* * $x); @c }
    method sum-topic($x)   { @!l.map({ $_ * $x }).sum }
    method sum-star($x)    { @!l.map(* + $x).sum }
    method sum-pointy($x)  { @!l.map(-> $v { $v - $x }).sum }
    method sum-kv($x)      { @!l.kv.map(-> $i, $v { $i * $v + $x }).sum }
    method join-topic($x)  { @!l.map({ $_ ~ $x }).join('-') }
    method count($x)       { @!l.map({ $_ + $x }).elems }
    method grep-topic($x)  { my @c = @!l.grep({ $_ > $x }); @c }
    method grep-star($x)   { my @c = @!l.grep(* > $x); @c }
    method grep-count($x)  { @!l.grep({ $_ > $x }).elems }
    method grep-sum($x)    { @!l.grep(-> $v { $v %% $x }).sum }
    method grep-join($x)   { @!l.grep(* != $x).join(',') }
    method in-expr($x)     { my $s = 10 + @!l.map({ $_ * $x }).sum; $s * 2 }
    method odd($x)         { my @c = @!l.grep({ $_ +& $x }); @c }
    method param(@p, $x)   { @p.map({ $_ * $x }).sum }
    method param-g(@p, $x) { @p.grep({ $_ eq $x }).elems }
    method store($x)       { my @c = @!l.map({ $_ + $x }); @c[0] = 99; @c.push(7); (@c.elems, @!l.join(' ')) }
    method gstore($x)      { my @c = @!l.grep({ $_ > $x }); @c[0] = 99; (@c.join(' '), @!l.join(' ')) }
    method eq-count(@p, $x)  { @p.grep({ $_ eq $x }).elems }
    method div-sum(@p, $x)   { @p.map({ $_ div $x }).sum }
    method mod-sum(@p, $x)   { @p.map({ $_ mod $x }).sum }
    method even(@p, $x)      { @p.grep({ $_ %% $x }).elems }
    method uneven(@p, $x)    { @p.grep(* !%% $x).elems }
    method negated(@p)       { my @c = @p.map({ -$_ }); @c }
    method plus(@p, $x)      { [+] @p.map({ $_ * $x }) }
    method times(@p, $x)     { 1 + [*] @p.grep(* > $x) }
    method largest(@p, $x)   { @p.map({ $_ * $x }).max }
    method smallest(@p, $x)  { @p.map(* * $x).min }
    method outer($_, $x)   { my $s = @!l.map({ $_ + $x }).sum; ($s, $_) }
}

# Enough calls for the body to be compiled, then the last answer.
sub hot(&call) {
    my $r;
    $r = call() for ^1200;
    $r
}

my $m = M.new;
check hot({ $m.topic(10) }), [11, 12, 13], 'map { $_ } into an array';
check hot({ $m.star(3) }), [3, 6, 9], 'map with a WhateverCode into an array';
check hot({ $m.sum-topic(2) }), 12, '.map({ $_ }).sum';
check hot({ $m.sum-star(1) }), 9, '.map(* + $x).sum';
check hot({ $m.sum-pointy(1) }), 3, '.map(-> $v { }).sum';
check hot({ $m.sum-kv(1) }), 11, '.kv.map(-> $i, $v { }).sum';
check hot({ $m.join-topic('x') }), '1x-2x-3x', '.map({ $_ }).join';
check hot({ $m.count(1) }), 3, '.map({ $_ }).elems';
check hot({ $m.grep-topic(1) }), [2, 3], 'grep { $_ } into an array';
check hot({ $m.grep-star(2) }), [3], 'grep with a WhateverCode into an array';
check hot({ $m.grep-count(1) }), 2, '.grep({ $_ }).elems';
check hot({ $m.grep-sum(2) }), 2, '.grep(-> $v { }).sum';
check hot({ $m.grep-join(2) }), '1,3', '.grep(* != $x).join';
check hot({ $m.in-expr(2) }), 44, 'a fold inside an expression';
check hot({ $m.odd(1) }), [1, 3], 'a grep whose verdict is an Int';
check hot({ $m.store(1) }), (4, '1 2 3'), 'a store into the result leaves the source alone';
check hot({ $m.gstore(1) }), ('99 3', '1 2 3'), 'and so does a store into a grep result';
check hot({ $m.outer('t', 1) }), (9, 't'), 'the topic of the method stays';

check hot({ $m.eq-count(<a b a>, 'a') }), 2, 'eq in a { $_ }';
check hot({ $m.div-sum([7, -7], 2) }), -1, 'div floors';
check hot({ $m.mod-sum([7, -7], 3) }), 3, 'mod is floored';
check hot({ $m.even([1, 2, 3, 4], 2) }), 2, '%%';
check hot({ $m.uneven([1, 2, 3], 2) }), 2, '!%%';
check $m.even([1.5, 2.25], 0.75), 2, '%% of Rats';
check $m.even([1.5e0, 2e0], 0.5e0), 2, '%% of Nums';
check $m.even([2 ** 70, 3], 2), 1, '%% of a big Int';
check $m.even([1, 2], 0), 0, '%% by zero is a Failure, which is false';
check hot({ $m.negated([1, -2]) }), [-1, 2], 'a prefix -';
check $m.negated([1.5, 2e0, 0e0]), [-1.5, -2e0, -0e0], 'a prefix - of a Rat and Nums';
check $m.negated([-(2 ** 63)]), [2 ** 63], 'and of an Int that widens';
check $m.negated(['3']), [-3], 'and of a string';

check hot({ $m.plus([1, 2, 3], 2) }), 12, '[+] of a map';
check $m.plus([], 2), 0, 'of an empty one';
check $m.plus([0.5, 1e0], 2), 3e0, 'of a Rat and a Num';
check $m.plus([2 ** 62, 2 ** 62], 2), 2 ** 64, 'a sum that widens';
check hot({ $m.times([1, 2, 3], 1) }), 7, '[*] of a grep in an expression';
check $m.times([1], 1), 2, 'of an empty one';
check hot({ $m.largest([1, 3, 2], 2) }), 6, '.max of a map';
check $m.largest([], 2), -Inf, 'of an empty one';
check $m.largest([1, 2.5, 2e0], 2), 5.0, 'of mixed numbers';
check hot({ $m.smallest([3, 1, 2], -1) }), -3, '.min of a map';

# The same methods over other elements.
check $m.param([], 2), 0, 'an empty list sums to 0';
check hot({ $m.param([1, 2], 2) }), 6, 'a parameter list';
check $m.param([1.5, 2], 2), 7.0, 'with a Rat';
check $m.param([1e0, 2], 2), 6e0, 'with a Num';
check $m.param(['3', 2], 2), 10, 'with a numeric string';
check $m.param([(1, 2), 3], 2), 10, 'with a list, which counts its elements';
check $m.param([True, 3], 2), 8, 'with a Bool';
check $m.param([2 ** 70], 2), 2 ** 71, 'with a big Int';
check hot({ $m.param-g(<a b a>, 'a') }), 2, 'grep by eq';
check $m.param-g(['a', 1, 'a'], '1'), 1, 'over mixed elements';
check $m.param-g([], 'a'), 0, 'over none';
check $m.param-g((1 xx 3).Array, 1), 3, 'over Ints';

# A type object has no number.
check (try $m.param([Int, 1], 2)).defined, False, 'a type object dies';

# An array element that is a container of the caller's.
my $v = 5;
my @bound = 1, 2;
@bound[1] := $v;
check $m.param(@bound, 2), 12, 'a bound element';
$v = 6;
check $m.param(@bound, 2), 14, 'and its new value';

# A failing block fails as the frame's own run does.
class D {
    method div(@p, $x) { @p.map({ $x div $_ }).sum }
}
my $d = D.new;
check hot({ $d.div([1, 2], 4) }), 6, 'div';
my $died = '';
{ $d.div([1, 0], 4); CATCH { default { $died = .^name } } }
check $died, 'X::Numeric::DivideByZero', 'a block that dies';
check $d.div([4, 2], 4), 3, 'and the method after it';

# A list class with methods of its own.
class L is Array {
    method grep(|) { ('mine', 'mine') }
}
my $l = L.new;
$l.push(1);
check $m.param-g($l, 'a'), 2, 'a class with its own grep';

say "1..$n";
exit $failed ?? 1 !! 0;
