use Test;

# A method's `|c` holds the arguments left over: a variable's own container,
# anything else as a value.

plan 48;

class T {
    has @.log;
    has $.held = 3;
    has @.list = 1, 2;
    method two($a, $b) { "$a-$b" }
    method opt($a, :$k = 'none') { "$a/$k" }
    method pass(|c) { self.two(|c) }
    method pass-opt(|c) { self.opt(|c) }
    method raku-of(|c) { c.raku }
    method count(|c) { c.elems ~ ':' ~ c.hash.keys.sort.join(',') }
    method after($x, |c) { "$x [" ~ c.list.join(' ') ~ '] ' ~ c.hash.sort.map({ .key ~ '=' ~ .value }).join(' ') }
    method inc($v is rw) { $v++ }
    method inc-named(:$v! is rw) { $v++ }
    method pass-inc(|c) { self.inc(|c) }
    method pass-inc-named(|c) { self.inc-named(|c) }
    method set(|c) { c[0] = 9 }
    method set-named(|c) { c<v> = 9 }
    method own(|c) { self.set($!held); $!held }
    method push-to(|c) { c[0].push(7) }
    method assign(|c) { c = 5 }
    method keep(|c) { @!log.push(c); c }
    method closure(|c) { -> { c[0] } }
    method topic(|c) { c[0] * 2 }
    method through(|c) { my &f = -> |d { self.two(|d) }; f(|c) }
    multi method m(Int $x, |c) { "Int " ~ c.elems }
    multi method m(Str $x, |c) { "Str " ~ c.elems }
    method nothing(|c) { c.elems + c.hash.elems }
}
class U is T {
    method pass(|c) { 'U' ~ callsame }
    method two(|c) { '<' ~ nextsame }
    method opt(|c) { '<' ~ callwith(|c) ~ '>' }
}

my $t = T.new;
for ^3 -> $i {
    is $t.pass($i, 'b'), "{$i}-b", "passes two arguments on, call $i";
}
{
    my $x = 1;
    $t.pass-inc($x) for ^3;
    is $x, 4, 'an is rw parameter behind |c writes the variable';
    $t.pass-inc-named(:v($x)) for ^3;
    is $x, 7, 'a named one too';
    $t.set($x) for ^2;
    is $x, 9, 'an element is the variable';
    $x = 1;
    $t.set-named(:v($x)) for ^2;
    is $x, 9, 'a named element is the variable';
}
{
    my @a = 1, 2;
    $t.push-to(@a) for ^2;
    is-deeply @a, [1, 2, 7, 7], 'an array is itself';
    dies-ok { $t.set(5) for ^2 }, 'a literal is no container';
    dies-ok { $t.assign(5) for ^2 }, 'a |c cannot be assigned';
}
is ($t.own for ^2)[1], 9, 'an attribute passed on by its own method';

is ($t.raku-of(1, 'a', :b, :c<d>) for ^2)[1], \(1, 'a', :b, :c<d>).raku, 'the capture of a call';
is ($t.raku-of() for ^2)[1], \().raku, 'of an empty call';
is ($t.count(1, |(2, 3), |%(k => 1), :z) for ^2)[1], '3:k,z', 'slips into |c';
is ($t.after(1, 2, 3, :k(4)) for ^2)[1], '1 [2 3] k=4', 'after a positional parameter';
is ($t.after(:k(4), 1, 2, :j(5)) for ^2)[1], '1 [2] j=5 k=4', 'named arguments before it';
is ($t.after(1) for ^2)[1], '1 [] ', 'no argument left';
dies-ok { $t.after() for ^2 }, 'a missing positional argument';

is ($t.pass-opt(1) for ^2)[1], '1/none', 'an optional named one left out';
is ($t.pass-opt(1, :k<v>) for ^2)[1], '1/v', 'and given';
{
    my %h = k => 'w';
    is ($t.pass-opt(1, |%h) for ^2)[1], '1/w', 'out of a slipped hash';
    my %g = v => 1;
    $t.pass-inc-named(|%g) for ^2;
    is %g<v>, 3, 'an is rw parameter writes the slipped hash';
}
throws-like { $t.pass(1) for ^2 }, Exception, 'too few arguments behind it';
throws-like { $t.pass(1, 2, 3) for ^2 }, Exception, 'too many';

is ($t.through($_, 5) for ^2)[1], '1-5', 'through a block with a |d';
is ($t.m(1, 2, 3) for ^2)[1], 'Int 2', 'a multi candidate';
is ($t.m('a', 2) for ^2)[1], 'Str 1', 'another one';
is ($t.nothing for ^2)[1], 0, 'no arguments';

{
    my @c = (1, 2).map: { $t.closure($_) };
    is @c.map({ $_() }).join(','), '1,2', 'a closure over the capture';
}
is (1, 2, 3).map({ $t.topic($_) }).join(','), '2,4,6', 'the topic';
{
    my @kept = (^3).map({ my $n = $_; $t.keep($n) });
    is @kept.map(*[0]).join(','), '0,1,2', 'captures that outlive the call';
    is $t.log.elems, 3, 'and are kept';
}
{
    my $x = 1;
    my $cap = $t.keep($x);
    $cap = $t.keep($x);
    $x = 5;
    is $cap[0], 5, 'a kept capture sees the variable';
}
{
    my $u = U.new;
    is ($u.pass($_, 'b') for ^2)[1], 'U1-b', 'callsame and nextsame hand the arguments on'
        or diag $u.pass(1, 'b');
    is ($u.opt($_, :k<v>) for ^2)[1], '<1/v>', 'callwith with the capture';
}
{
    my $x is default(4) = 2;
    is ($t.raku-of($x, Int, Nil) for ^2)[1], $t.raku-of(2, Int, Nil), 'type objects and Nil';
    my Int $u;
    is ($t.count($u, $u) for ^2)[1], '2:', 'an undefined variable twice';
    is ($t.pass(my $ = 1, my $ = 2) for ^2)[1], '1-2', 'two anonymous variables';
}
{
    sub outer($p) { $t.set($p) }
    dies-ok { outer(5) for ^2 }, 'a read-only parameter';
    sub copied($p is copy) { $t.set($p); $p }
    is (copied(5) for ^2)[1], 9, 'an is copy parameter';
}
{
    my $p = a => 1;
    is ($t.count($p) for ^2)[1], '1:', 'a Pair in a variable is positional';
    is ($t.count((a => 1)) for ^2)[1], '1:', 'and one in parentheses';
}
{
    my @a = 1, 2;
    $t.set(@a[0]) for ^2;
    is @a[0], 9, 'an array element';
    my %h = x => 1;
    $t.set(%h<x>) for ^2;
    is %h<x>, 9, 'a hash element';
}
is (T.count(1, :a) for ^2)[1], '1:a', 'on a type object';
{
    my $y = 0;
    my &blk = { $t.pass-inc($y) };
    blk() for ^3;
    is $y, 3, 'a variable a block captured';
}
is ($t."pass"(1, 2) for ^2)[1], '1-2', 'a method called by name';
{
    my $m = $t.^lookup('pass');
    is ($m($t, 1, 2) for ^2)[1], '1-2', 'the method as a code object';
}
