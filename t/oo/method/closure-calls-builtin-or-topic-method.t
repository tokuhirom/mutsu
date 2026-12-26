use Test;

plan 41;

# A closure in a variable whose body calls a built-in function, or a method
# on its implicit topic.

# built-in functions
my &rt = -> $n { sqrt($n) };
is rt(16), 4, 'sqrt';
is rt(25), 5, '... again';
my &ab = -> $n { abs($n) + 1 };
is ab(-4) + ab(4), 10, 'abs in an expression';
my &sb = -> $s { substr($s, 1, 2) };
is sb('abcd'), 'bc', 'substr';
is sb('wxyz'), 'xy', '... again';
my $sep = '-'; my @more = 7, 8;
my &jn = -> $x { join($sep, $x, |@more) };
is jn(1), '1-7-8', 'join of captured variables';
$sep = '+';
is jn(2), '2+7+8', '... after a store';
my &mx = -> $a, $b { max($a, $b) - min($a, $b) };
is mx(3, 10), 7, 'max and min';
is mx(10, 3), 7, '... again';
my &sf = -> $x { sprintf('%03d', $x) };
is sf(7) ~ sf(42), '007042', 'sprintf';
{
    sub abs($x) { "my $x" }
    my &own = -> $n { abs($n) };
    is own(-1), 'my -1', 'a lexical sub of a built-in name';
    is own(-2), 'my -2', '... again';
}
is ab(-1), 2, '... which stays in its scope';
{
    my &uc = -> $x { "code $x" };
    my &own = -> $s { uc($s) };
    is own('a'), 'code a', 'a code variable of a built-in name';
}
dies-ok { rt(Failure.new('no')).sink; -> $n { sqrt($n) }(Failure.new('no')).sink }, 'a Failure argument dies';

# methods on the topic
my &len = { .chars };
is len('abc'), 3, 'a built-in method';
is len('abcd') + len(12), 6, '... again';
class P {
    has $.n is rw;
    has $.m = 100;
    method add($x) { $!n + $x }
    method raw(\s:) { s = 5; 'raw' }
    method bump() { $!n++ }
}
my &n = { .n };
is n(P.new(n => 1)) + n(P.new(n => 2)), 3, 'an accessor';
my $k = 10;
my &ad = { .add($k) * 2 };
is ad(P.new(n => 1)), 22, 'a method with a captured argument';
$k = 20;
is ad(P.new(n => 1)), 42, '... after a store';
my &two = { .n + .m };
is two(P.new(n => 1)), 101, 'two reads of the topic';
is two(P.new(n => 2, m => 1)), 3, '... again';
my $o = P.new(n => 3);
my &bm = { .bump };
bm($o); bm($o);
is $o.n, 5, 'a method that changes the object';

# the topic is the variable
my &rw = { .raw };
my $v = P.new;
is rw($v), 'raw', 'a raw invocant';
is $v, 5, '... writes the variable';
my $w = P.new;
rw($w);
is $w, 5, '... and again';
my $u;
my &ps = { .push(3) };
ps($u);
is-deeply $u, [3], 'push on an undefined topic vivifies the variable';
my @l = 1, 2;
ps(@l);
is-deeply @l, [1, 2, 3], 'push on an array';
my $g = 'g';
class W { method w { $g = 'changed'; 1 } }
my $holder = W.new;
class R { method w { $holder = 'swapped'; 1 } }
$holder = R.new;
my &rr = { .w; $_ };
is rr($holder), 'swapped', 'a method that writes the variable, read back';

# the caller's topic
$_ = 'outer';
is len('abc'), 3, 'with a topic in the caller';
is $_, 'outer', '... which stays';
is n(P.new(n => 1)), 1, 'an accessor with a topic in the caller';
is $_, 'outer', '... which stays too';

# loops over the same blocks
is ('a', 'bb').map(&len).sum, 3, 'the same block under map';
is len('abc'), 3, '... and called again';
is (P.new(n => 1), P.new(n => 2)).map(&n).sum, 3, 'an accessor block under map';
is-deeply (P.new(n => 1), P.new(n => 2)).map({ .add(1) }).List, (2, 3), 'a method block under map';
is <a bbb cc>.sort(&len).join(','), 'a,cc,bbb', 'sort by a block';
is <a bbb cc>.first({ .chars == 3 }), 'bbb', 'first with a block';
throws-like { n(5) }, X::Method::NotFound, 'a missing method on the topic';
{
    my $undef = Str;
    my &it = { "<$_>" };
    my @warned;
    { it('x'); it($undef); CONTROL { when CX::Warn { @warned.push(.message); .resume } } }
    is @warned.elems, 1, 'an undefined topic warns';
}
