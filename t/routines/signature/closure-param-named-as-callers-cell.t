# A block whose parameter has the name of a captured variable of its caller:
# the call sees its own argument, and the caller keeps its variable.
use Test;

plan 21;

my &one  = -> $n { $n * 10 };
my &two  = -> UInt:D $n, UInt:D $dim { $n * 10 + $dim };
my &late = -> $n { my $k = $n; $k.Str ~ $n };
my &meth = -> $n { $n.succ.Str };
my &make = -> $n { -> { $n } };
my &copy = -> $n is copy { $n += 100; $n };
my &whatever = * + 1;

class Caller {
    has &.f;
    method direct($v) { my $n; $n = $v; my &peek = { $n }; my $r = self.f.($n); ($r, $n, peek()) }
    method mapped($v) { my $n; $n = $v; (^3).map({ self.f.($n + $_) }).List }
    method nested($v) { my $n = $v; my $dim = 2; (^2).map(-> $m { (^$dim).map({ self.f.($n + $m, $_) }).List }).List }
    method other($v)  { my $n = 1000; my &peek = { $n++ }; peek(); my $r = self.f.($v); ($r, $n) }
}

is-deeply Caller.new(f => &one).direct(4), (40, 4, 4), 'the argument is the same-named variable';
is-deeply Caller.new(f => &one).mapped(4), (40, 50, 60), 'inside a .map block';
is-deeply Caller.new(f => &two).nested(4), ((40, 41), (50, 51)), 'two of them, in nested .map blocks';
is-deeply Caller.new(f => &one).other(3), (30, 1001), 'the argument is another value';
is-deeply Caller.new(f => &late).other(3), ('33', 1001), 'a body with a my';
is-deeply Caller.new(f => &meth).other(3), ('4', 1001), 'a body calling methods';
is-deeply Caller.new(f => &copy).other(3), (103, 1001), 'an is copy parameter';
is-deeply Caller.new(f => &whatever).other(3), (4, 1001), 'a WhateverCode';

{
    my ($first, $n) = Caller.new(f => &make).other(3);
    is $first(), 3, 'a closure made by the body captures the parameter';
    is $n, 1001, 'and the caller keeps its own';
}

{
    my $seen;
    my &reads = -> $n { $seen = $n; inner($n) };
    sub inner($x) { my $n = $x + 1; $n }
    is-deeply Caller.new(f => &reads).other(5), (6, 1001), 'the body calls a sub with a $n of its own';
    is $seen, 5, 'and stores into a captured variable';
}

{
    my $n = 7;
    my &outer = -> $x { $x + $n };
    sub call-it($v) { my $n = 100; my &p = { $n = $n + 1 }; p(); (outer($v), $n) }
    is-deeply call-it(1), (8, 101), 'a captured $n is the closure\'s, not the caller\'s';
}

{
    sub rec($n) { my $m = $n; my &g = -> $n { $n <= 0 ?? 0 !! $n + g($n - 1) }; my &peek = { $m }; g($m) + peek() }
    is rec(5), 20, 'recursion through the same name';
}

for ^3 {
    my @rows = (^2).map(-> $m { (^2).map({ two($m, $_) }) });
    is-deeply @rows.map(*.List).List, ((0, 1), (10, 11)), "Seqs read later ($_)";
}

{
    my $n = 3;
    my &w = { $n };
    my $r = 0;
    for ^300 { $r += one($n) }
    is $r, 9000, 'many calls';
    is w(), 3, 'the variable is untouched';
    $n = 'str';
    dies-ok { two($n, 1) }, 'a type mismatch after many matches';
}

{
    my @log;
    my &g = -> $n { @log.push: $n; $n };
    sub f { my $n = 1; my &k = { $n++ }; k(); g($n); k(); g($n); @log }
    is-deeply f(), [2, 3], 'the argument is read at the call';
}
