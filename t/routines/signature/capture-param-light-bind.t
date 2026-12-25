use Test;

# `sub f(|c)`: the Capture holds the arguments' own containers, whichever call
# path binds it. Every shape is called several times, so a warm call site is
# tested as well as a cold one.
plan 41;

sub inc($x is rw) { $x++ }
sub fwd(|c) { inc(|c) }
{
    my $v = 1;
    fwd($v) for ^3;
    is $v, 4, 'a forwarded capture writes the caller variable';
}
{
    sub caller-param($p) { my $l = $p; fwd($l) for ^3; $l }
    is caller-param(10), 13, 'a routine local is written through';
    is caller-param(20), 23, 'on a later call as well';
}
{
    my Int $t = 1;
    sub put($x is rw) { $x = 'str' }
    sub fput(|c) { put(|c) }
    fput($t) for ^0;
    dies-ok { fput($t) }, 'the caller variable keeps its type';
    is $t, 1, 'and its value';
}
{
    my $u;
    sub set($x is rw) { $x = 5 }
    sub fset(|c) { set(|c) }
    fset($u);
    is $u, 5, 'an undefined variable is a container too';
}
sub els(|c) { c.elems }
is (^3).map({ els() }).join(','), '0,0,0', 'no arguments';
is (^3).map({ els(1, 2) }).join(','), '2,2,2', 'two arguments';
is (^3).map({ els($_) }).join(','), '1,1,1', 'the topic';
is els(1, :a, b => 2), 1, 'named arguments are no elements';
sub keys-of(|c) { c.hash.keys.sort.join(',') }
is (^2).map({ keys-of(1, :a, b => 2) }).join(';'), 'a,b;a,b', 'they are in its hash';
is keys-of(1), '', 'and a call without one has none';
my %h = p => 1;
is keys-of(|%h), 'p', 'a slipped hash gives named arguments';
is els(|(1, 2, 3)), 3, 'a slipped list gives elements';
is els((a => 1)), 1, 'a parenthesized pair is positional';

sub gist-of(|c) { c.raku }
{
    my @a = 1, 2; my %o = k => 3; my $s = 'x';
    is gist-of(@a, %o, $s), '\([1, 2], {:k(3)}, "x")', 'aggregates and a scalar' for ^2;
    is gist-of(@a[0], %o<k>), '\(1, 3)', 'elements';
    sub grow(|c) { c[0].push(9) }
    grow(@a);
    is-deeply @a, [1, 2, 9], 'an array argument is the array itself';
    sub setel($x is rw) { $x = 7 }
    sub fsetel(|c) { setel(|c) }
    grow(@a) for ^2;
    is @a.elems, 5, 'on a warm site too';
}
sub first-and-rest($a, |c) { "$a:{c.list.join('-')}" }
is (^2).map({ first-and-rest($_, 1, 2) }).join(' '), '0:1-2 1:1-2', 'after a positional';
is first-and-rest(5), '5:', 'which may be all there is';
dies-ok { EVAL 'first-and-rest()' }, 'a missing positional is an error';

sub snap(|c) { my $f = { c.list.join(',') }; $f }
{
    my @f = (1, 2, 3).map({ snap($_, $_ * 2) });
    is @f.map({ $_() }).join(' '), '1,2 2,4 3,6', 'a closure keeps its call\'s capture';
}
{
    my $x = 1;
    sub live(|c) { $x = 42; c[0] }
    is live($x), 42, 'the element is the variable, not a copy';
}
{
    sub ro($x) { fwd($x) }
    dies-ok { ro(1) }, 'a read-only parameter stays read-only';
    dies-ok { fwd(1) }, 'and so does a literal';
}
{
    sub assign(|c) { c = 5 }
    dies-ok { assign(1) }, 'the capture itself cannot be assigned';
    dies-ok { assign(:x) }, 'nor when it holds a named argument';
    my class C { method m(|c) { c = 5 } }
    dies-ok { C.m(1) }, 'nor in a method';
}
multi m(Int $a, |c) { "int {c.elems}" }
multi m(Str $a, |c) { "str {c.elems}" }
is (1, 'a', 2, 'b').map({ m($_, 1, 2) }).join(','), 'int 2,str 2,int 2,str 2', 'multi candidates';
{
    sub w(|c) { "w{c.elems}" }
    my @r;
    for ^4 { &w.wrap(-> |d { '<' ~ callwith(|d, 0) ~ '>' }) if $_ == 2; @r.push: w(1, 2) }
    is @r.join(' '), 'w2 w2 <w3> <w3>', 'a routine wrapped between two calls';
}
sub sum-rec($n, |c) { $n ?? sum-rec($n - 1, |c, $n) !! c.list.sum }
is sum-rec(10), 55, 'recursion through the capture';
sub outer(|c) { inner(|c) }
sub inner(|c) { fwd(|c) }
{
    my $v = 1;
    outer($v) for ^3;
    is $v, 4, 'three captures deep';
}
{
    my \t = 3;
    is gist-of(t), '\(3)', 'a sigilless value';
    is gist-of(Int), '\(Int)', 'a type object';
    my $o := 5;
    is gist-of($o), '\(5)', 'a variable bound to a value';
}
{
    my $a = 1; my $b = 2;
    sub swap(|c) { my $t = c[0]; c[0] = c[1]; c[1] = $t; 1 }
    swap($a, $b);
    is "$a $b", '2 1', 'an assignment to an element reaches the variable';
    sub same(|c) { c[0] = 5; c[1] }
    is same($a, $a), 5, 'the same variable twice is one container';
}
is els(1|2), 1, 'a junction is one element';
sub nxt(|c) { my $r = 0; for c.list { $r += $_ }; $r }
is (^3).map({ nxt(1, $_) }).join(','), '1,2,3', 'the elements read in a loop';
