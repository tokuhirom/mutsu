use v6;
use Test;

# `$h{1..2} = 5, 6` assigns to one element per key of the range, wherever the
# hash is held.
plan 16;

my $h = {};
$h{1..2} = 5, 6;
is-deeply $h, ${ 1 => 5, 2 => 6 }, 'a hash in a scalar';
$h{'a' ..^ 'c'} = 7, 8;
is-deeply $h{'a', 'b'}, (7, 8), 'a range of strings';
is-deeply ($h{3..4} = 1, 2), (1, 2), 'the value of the assignment';

my $fresh;
$fresh{^2} = 5, 6;
is-deeply $fresh, ${ 0 => 5, 1 => 6 }, 'an undefined scalar';

my %nested = x => {}, y => { z => {} };
%nested<x>{1..2} = 5, 6;
is-deeply %nested<x>, ${ 1 => 5, 2 => 6 }, 'a hash in a hash';
%nested<y><z>{1..2} = 5, 6;
is-deeply %nested<y><z>, ${ 1 => 5, 2 => 6 }, '... two levels down';
my @a = {},;
@a[0]{1..2} = 5, 6;
is-deeply @a[0], ${ 1 => 5, 2 => 6 }, 'a hash in an array';

class A { has $.h = {}; method fill { $!h{1..2} = 5, 6; $.h{3..4} = 7, 8; $!h } }
is-deeply A.new.fill, { 1 => 5, 2 => 6, 3 => 7, 4 => 8 }, 'an attribute';

my $bound = {};
my ($x, $y) = 1, 2;
$bound{1..2} := $x, $y;
$x = 9;
is-deeply $bound, ${ 1 => 9, 2 => 2 }, 'binding';

given {} { .{1..2} = 5, 6; is-deeply $_, { 1 => 5, 2 => 6 }, 'the topic' }

my %object{Any};
my $held = %object;
$held{1..2} = 5, 6;
is-deeply %object.keys.sort.List, (1, 2), 'an object hash keeps the keys themselves';

my $range = 1..2;
my $single = {};
$single{$range} = 5;
is-deeply $single.keys.List, ('1 2',), 'an itemized range is one key';

my $empty = {};
$empty{2..1} = 5, 6;
is $empty.elems, 0, 'an empty range assigns nothing';

my class H is Hash { }
my $i = H.new;
$i{1..2} = 5, 6;
is-deeply $i{1, 2}, (5, 6), 'an instance of a Hash subclass';

my $literal = :{};
$literal{1, 2.5} = 5, 6;
is-deeply $literal.keys.sort.List, (1, 2.5), 'a list of keys of an object hash in a scalar';
my %typed{Int};
my $alias = %typed;
throws-like { $alias{"a", "b"} = 5, 6 }, X::TypeCheck::Binding, '... and their type is checked';
