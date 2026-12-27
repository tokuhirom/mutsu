use v6;
use Test;

# `andthen`, `orelse` and `notandthen` call a routine literal on their right
# with the value before it, as they call a block.

plan 19;

is (42 andthen sub ($x) { $x + 1 }), 43, 'andthen calls a sub literal';
is (42 andthen (sub ($x) { $x + 1 })), 43, '... also in parentheses';
is (42 andthen sub { @_[0] + 1 }), 43, '... also one that reads @_';
is (42 andthen sub { 5 }), 5, '... also one without parameters';
is (42 andthen sub foo($x) { $x + 1 }), 43, '... also a named one';
is (42 andthen anon method { self + 1 }), 43, 'andthen calls a method literal';
is (42 andthen sub ($x, $y = 3) { $x + $y }), 45, 'an optional parameter keeps its default';
is (42 andthen sub ($x) { return $x + 1 }), 43, 'return leaves the sub';
is (Any orelse sub ($x) { 'got ' ~ $x.raku }), 'got Any', 'orelse calls a sub literal';
is (Any notandthen sub ($x) { 'got ' ~ $x.raku }), 'got Any', 'notandthen calls a sub literal';
is (42 andthen 5 andthen sub ($x) { $x + 1 }), 6, 'a chain passes the value before it';
is ([andthen] 42, sub ($x) { $x + 1 }), 43, '[andthen] calls a sub literal';
is ([andthen] 42, -> $x { $x + 1 }), 43, '[andthen] calls a pointy block';
is ([orelse] Any, sub ($x) { 9 }), 9, '[orelse] calls a sub literal';
is (sub ($x) { $x + 1 } Randthen 42), 43, 'Randthen calls the sub literal on its left';
is-deeply ((42,) Zandthen (sub ($x) { $x + 1 },)).List, (43,), 'Zandthen calls a sub in its list';

my &f = sub ($x) { $x + 1 };
is (42 andthen &f).^name, 'Sub', 'a variable holding a sub is a value';
my $x = 1;
$x andthen sub ($y is rw) { $y = 5 };
is $x, 5, 'an rw parameter is bound to the variable before it';
throws-like { 42 andthen sub ($x, $y) { } }, Exception, message => /'Too few positionals'/,
    'a sub that needs more arguments is refused';
