use Test;

# An omitted `:@y`, `:%y` or `:&y` of a sub binds a value of the call's own,
# and one with a default evaluates it for each call.

plan 51;

my Int @y = 100, 200;
sub a($x, :@y)          { @y.push($x); @y }
sub h($x, :%y)          { %y{$x} = 1; %y }
sub c($x, :&y)          { &y.defined ?? y($x) !! &y.^name }
sub ad($x, :@y = [1, 2]) { @y.push($x); @y }
sub al(:@y = (1, 2))    { @y.^name ~ @y.elems }
sub ae(:@y = ())        { @y.^name ~ @y.elems }
sub hd($x, :%y = { k => 1 }) { %y{$x} = 1; %y }
sub cd($x, :&y = &lc)   { y($x) }
sub cb($x, :&y = { $_ * 2 }) { y($x) }
sub req(:@y!)           { @y.elems }
sub creq(:&y!)          { y() }
sub two(:@y, :%z, :&f, :$k = 2) { "{@y.elems}{%z.elems}{&f.defined}$k" }
sub bad(:@y = 5)        { @y }
sub badc(:&y = 5)       { &y }
sub later(:&f)          { my &g = { &f.defined }; g() }
sub prev($n, :@y = [$n, $n + 1]) { @y }
sub same(@x, :@y = @x)  { @y.push(0); @y }
sub handed($x, :&y, :@z)  { c($x, :&y) ~ a($x, y => @z).elems }
sub rec($n, :@y)        { @y.push($n); $n ?? rec($n - 1, :@y) !! @y }
sub untyped($x, :@y)        { @y.push($x); @y.push('s'); @y }
sub mix($x, :$k, :@y, *%r) { [~] $x, $k // 'u', @y.elems, %r.elems }
multi mm(:&y!)          { 'code' }
multi mm(:@y)           { "array {@y.elems}" }

for ^2 {
    is-deeply a(1), [1], 'an omitted array is new';
    is-deeply h('q'), { q => 1 }, 'an omitted hash is new';
    is c(1), 'Callable', 'an omitted &y is Callable';
    is c(1, y => * + 1), 2, 'a given one is called';
    is-deeply ad(3), [1, 2, 3], 'an array default is new';
    is-deeply hd('q'), { k => 1, q => 1 }, 'a hash default is new';
    is cd('ABC'), 'abc', 'a code default';
    is cb(4), 8, 'a block default';
}

my @mine = 5;
is-deeply a(6, y => @mine), [5, 6], 'a given array';
is-deeply @mine, [5, 6], 'is the caller\'s';
is-deeply ad(7, y => @mine), [5, 6, 7], 'also with a default';
is-deeply @mine, [5, 6, 7], 'which is the caller\'s too';
my %mine = a => 1;
hd('b', y => %mine);
is-deeply %mine, { a => 1, b => 1 }, 'a given hash is the caller\'s';
is cb(4, y => { $_ + 1 }), 5, 'a given block before a default';
sub named($x) { "n$x" }
is cd('A', y => &named), 'nA', 'a given sub before a default';
is al, 'List2', 'a list default';
is ae, 'List0', 'an empty list default';
dies-ok { &req() }, 'a required array left out';
is req(y => [1]), 1, 'and given';
dies-ok { &creq() }, 'a required &y left out';
is creq(y => { 'r' }), 'r', 'and given';
is two, '00False2', 'several left out';
is two(y => [1], f => &lc), '10True2', 'some given';
is two(z => { a => 1 }, k => 3), '01False3', 'others given';
is two(k => 4), '00False4', 'only the scalar given';
throws-like { bad }, X::TypeCheck, 'a default that is no Positional';
throws-like { badc }, X::TypeCheck, 'a default that is no Callable';
throws-like { c(1, y => 5) }, X::TypeCheck, 'an argument that is no Callable';
throws-like { a(1, y => 5) }, X::TypeCheck, 'an argument that is no Positional';
is later, False, 'a closure sees an omitted &f';
is later(f => &lc), True, 'and a given one';
is-deeply prev(3), [3, 4], 'a default that reads an earlier parameter';
my @s = 1, 2;
is-deeply same(@s), [1, 2, 0], 'a default that is an earlier parameter';
is-deeply @s, [1, 2, 0], 'is its container';
is handed(1), 'Callable1', 'omitted ones passed on';
is handed(1, y => * + 4, z => [1, 2]), '53', 'given ones passed on';
is-deeply rec(2), [2, 1, 0], 'one array through a recursion';
is-deeply untyped(1), [1, 's'], 'no type of an outer variable of the name';
is-deeply @y, (my Int @ = 100, 200), 'which is left alone';
is mix(1, :2k), '1200' , 'with a slurpy hash';
is mix(1, :2k, :3q, y => [5]), '1211', 'which takes the rest';
is mm(y => { 1 }), 'code', 'a multi with a required &y';
is mm(), 'array 0', 'and one with an omitted array';
