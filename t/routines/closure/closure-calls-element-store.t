use Test;

plan 39;

# A closure in a variable whose body stores into a captured array or hash.

my @a = 1, 2, 3;
my &set = -> $i, $v { @a[$i] = $v };
is set(0, 10), 10, 'an element store is its value';
set(1, 20);
is-deeply @a, [10, 20, 3], '... in the captured array';
set(5, 1);
is @a.elems, 6, '... past the end';
nok @a[4].defined, '... leaves a hole';
set(0, 5) = 7;
is @a[0], 7, 'the value is the container';
@a = 1, 2;
set(0, 9);
is-deeply @a, [9, 2], 'after an assignment to the array';

my %h;
my &put = -> $k, $v { %h{$k} = $v; %h.elems };
is put('a', 1), 1, 'a hash store';
is put('b', 2), 2, '... again';
is-deeply %h, {a => 1, b => 2}, '... in the captured hash';
my &count = -> $k { %h{$k}++ };
is count('a'), 1, 'an increment';
is count('new').defined, True, '... of a missing key';
is-deeply %h, {a => 2, b => 2, new => 1}, '... in the hash';
my &down = -> $k { --%h{$k} };
is down('a') + down('b'), 2, 'a decrement';
my &has = -> $k { %h{$k}:exists };
ok has('a') && has('b'), 'an exists adverb';
nok has('zz'), '... of a missing key';
nok %h<zz>:exists, '... which stays missing';

my &add = -> $i, $v { @a[$i] += $v };
is add(0, 1), 10, 'a compound assignment';
is add(1, 1), 3, '... again';
is-deeply @a, [10, 3], '... in the array';

my @p;
my &push-it = -> $v { @p.push($v); 1 };
push-it($_) for 1..3;
is-deeply @p, [1, 2, 3], 'push in a statement';
my &unset = { @p = () };
unset();
push-it(4);
is-deeply @p, [4], 'after a closure emptied it';

# typed and constant containers
my Int @t = 1, 2;
my &st = -> $v { @t[0] = $v };
st(5);
is @t[0], 5, 'a typed array';
throws-like { st('x') }, X::TypeCheck::Assignment, '... checks the element';
is @t[0], 5, '... and keeps it';
my %d is default(7);
my &gd = -> $k { %d{$k}++ };
gd('x'); gd('x');
is %d<x>, 9, 'a hash with a default';
my @s[2];
my &ss = -> $i { @s[$i] = 1 };
ss(1);
dies-ok { ss(2) }, 'a shaped array checks its bounds';

# each closure has the variable it was made over
my @subs = (1, 2).map: -> $n { my @own = $n; -> $v { @own[1] = $v; @own.sum } };
is @subs[0](10) ~ ' ' ~ @subs[1](10), '11 12', 'a variable per closure';
is @subs[0](20) ~ ' ' ~ @subs[1](10), '21 12', '... kept between calls';

# a routine's variable, through a caller with one of the same name
sub make { my @q = 0; -> $v { @q[0] += $v } }
sub caller-of(&f) { my @q = 100; f(1); f(1); @q[0] }
my &acc = make();
is caller-of(&acc), 100, 'the caller has an array of the same name';
is acc(0), 2, '... and the closure its own';
sub rec($n) { my @r; my &f = -> $v { @r[$v] = $n; rec($n - 1) if $n; @r[$v] }; f(1) }
is rec(3), 3, 'a recursive maker';

# bound and shared containers
my @x = 1, 2; my @y := @x;
my &sy = -> $v { @y[0] = $v };
sy(8); sy(9);
is-deeply @x, [9, 2], 'a bound array';
my @seen;
my &log = -> $v { @seen.push($v) if $v; @seen.elems };
is (^4).map(&log).join(','), '0,1,2,3', 'the same body under map';
is log(5), 4, '... and called';
my &nested = -> $k { %h{$k} = [1]; %h{$k}.push(2); %h{$k}.elems };
is nested('n') + nested('n'), 4, 'an array in the hash';
my &both = -> $i { @a[$i], %h<a> };
is-deeply both(0).List, (10, 1), 'elements in a list';
both(0)[0] = 77;
is @a[0], 77, '... are containers';
{
    my @b = 1; my &sb = -> $v { @b[0] = $v; @b };
    is-deeply sb(3), [3], 'the array as the value';
    sb(4).push(5);
    is-deeply @b, [4, 5], '... is the array';
}
