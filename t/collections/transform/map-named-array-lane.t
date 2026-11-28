use Test;

# `@a.map(&f)` on a plain Array reaches its deferred map without the mutable
# dispatch chain (bench-ctor's `@!resources = @!resources.map(*.flat)`). The
# answer must be the chain's: a lazy Seq whose callback runs at consumption
# and writes a `$_` mutation back into the array, and every receiver or
# callback the lane does not take keeps its own behaviour.

plan 13;

class Dist {
    has @.resources;
    submethod TWEAK(:@!resources) { @!resources = @!resources.map(*.flat) }
}
is Dist.new.resources.elems, 0, 'an empty attribute array maps to nothing';
is Dist.new(resources => [<a b>, 'c']).resources.join(','), 'a b,c',
    'a WhateverCode over an attribute array';

my @a = 1, 2, 3;
is @a.map(* * 2).join(','), '2,4,6', 'a WhateverCode over a local array';
is @a.map({ $_ + 1 }).join(','), '2,3,4', 'a block';
isa-ok @a.map(*.self), Seq, 'the result is a Seq';

my $ran = 0;
my $s = @a.map({ $ran++; $_ });
is $ran, 0, 'the callback runs at consumption';
my @r = @$s;
is $ran, 3, 'once per element';

my @w = 1, 2, 3;
@w.map({ $_++ });
is @w.join(','), '2,3,4', 'a sunk map writes $_ back into the array';

my @h = 1, 2;
is @h.map(-> $x, $y { $x + $y }).join(','), '3', 'a two-parameter block';

throws-like { my @x = 1; @x.map(42).list }, X::Cannot::Map, 'a non-callable dies as before';

class C does Positional { method map(&f) { 'user map' } }
my @c := C.new;
is @c.map(*.self), 'user map', 'a user class receiver keeps its own map';

my @l = 1..Inf;
is @l.map(* + 1).head(3).join(','), '2,3,4', 'a lazy array stays lazy';

my @e;
is @e.map(*.flat).elems, 0, 'an empty local array';
