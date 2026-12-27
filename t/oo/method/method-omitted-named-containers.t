use Test;

# An omitted `:@y`, `:%y` or `:&y` of a method binds a value of the call's own,
# and one with a default evaluates it for each call.

plan 44;

class C {
    has @.items = 7, 8;
    has $.w = 3;
    method a($x, :@y)          { @y.push($x); @y }
    method h($x, :%y)          { %y{$x} = 1; %y }
    method c($x, :&y)          { &y.defined ?? y($x) !! &y.^name }
    method cs(:&y)             { &y }
    method ad($x, :@y = [1, 2]) { @y.push($x); @y }
    method al(:@y = (1, 2))    { @y.^name ~ @y.elems }
    method ai(:@y = @!items)   { @y }
    method hd($x, :%y = { k => 1 }) { %y{$x} = 1; %y }
    method cd($x, :&y = &lc)   { y($x) }
    method cb($x, :&y = { $_ * 2 }) { y($x) }
    method cw(:&y = { $!w })   { y() }
    method req(:@y!)           { @y.elems }
    method creq(:&y!)          { y() }
    method two(:@y, :%z, :&f, :$k = 2) { "{@y.elems}{%z.elems}{&f.defined}$k" }
    method bad(:@y = 5)        { @y }
    method badc(:&y = 5)       { &y }
    method later(:&f)          { my &g = { &f.defined }; g() }
    method prev($n, :@y = [$n, $n + 1]) { @y }
    multi method mm(:&y!)      { 'code' }
    multi method mm(:@y)       { "array {@y.elems}" }
}

my $o = C.new;

for ^2 {
    is-deeply $o.a(1), [1], 'an omitted array is new';
    is-deeply $o.h('q'), { q => 1 }, 'an omitted hash is new';
    is $o.c(1), 'Callable', 'an omitted &y is Callable';
    is $o.c(1, y => * + 1), 2, 'a given one is called';
    is-deeply $o.ad(3), [1, 2, 3], 'an array default is new';
    is-deeply $o.hd('q'), { k => 1, q => 1 }, 'a hash default is new';
    is $o.cd('ABC'), 'abc', 'a code default';
    is $o.cb(4), 8, 'a block default';
}

my @mine = 5;
is-deeply $o.a(6, y => @mine), [5, 6], 'a given array';
is-deeply @mine, [5, 6], 'is the caller\'s';
is-deeply $o.ad(7, y => @mine), [5, 6, 7], 'also with a default';
is-deeply @mine, [5, 6, 7], 'which is the caller\'s too';
my %mine = a => 1;
$o.hd('b', y => %mine);
is-deeply %mine, { a => 1, b => 1 }, 'a given hash is the caller\'s';
is $o.cb(4, y => { $_ + 1 }), 5, 'a given block before a default';
sub named($x) { "n$x" }
is $o.cd('A', y => &named), 'nA', 'a given sub before a default';
is $o.al, 'List2', 'a list default';
is-deeply $o.ai, [7, 8], 'a default that is an attribute';
$o.ai.push(9);
is-deeply $o.items, [7, 8, 9], 'is that attribute\'s container';
is $o.cw, 3, 'a block default that reads an attribute';
dies-ok { $o.req }, 'a required array left out';
is $o.req(y => [1]), 1, 'and given';
dies-ok { $o.creq }, 'a required &y left out';
is $o.creq(y => { 'r' }), 'r', 'and given';
is $o.two, '00False2', 'several left out';
is $o.two(y => [1], f => &lc), '10True2', 'some given';
is $o.two(z => { a => 1 }, k => 3), '01False3', 'others given';
throws-like { $o.bad }, X::TypeCheck, 'a default that is no Positional';
throws-like { $o.badc }, X::TypeCheck, 'a default that is no Callable';
throws-like { $o.c(1, y => 5) }, X::TypeCheck, 'an argument that is no Callable';
throws-like { $o.a(1, y => 5) }, X::TypeCheck, 'an argument that is no Positional';
is $o.later, False, 'a closure sees an omitted &f';
is $o.later(f => &lc), True, 'and a given one';
is-deeply $o.prev(3), [3, 4], 'a default that reads an earlier parameter';
is $o.mm(y => { 1 }), 'code', 'a multi with a required &y';
is $o.mm, 'array 0', 'and one with an omitted array';
is $o.cs.^name, 'Callable', 'returning an omitted &y';
