use v6;
use Test;

# `$obj<k> = v` on an object with an AT-KEY/AT-POS and no ASSIGN-KEY/ASSIGN-POS
# assigns to what the method returned: a value refuses, a container stores.

plan 41;

my class Value-Hash { has %.h; method AT-KEY($k) { %!h{$k} } }
my class Value-List { has @.l; method AT-POS($i) { @!l[$i] } }
my class Rw-Hash { has %.h; method AT-KEY($k) is rw { %!h{$k} } }
my class Raw-Hash { has %.h; method AT-KEY($k) is raw { %!h{$k} } }
my class ReturnRw-List { has @.l; method AT-POS($i) { return-rw @!l[$i] } }

sub refused(&code, $message, $name) {
    code();
    flunk $name;
    CATCH { default { like .message, $message, $name } }
}

my $int = /^ 'Cannot modify an immutable Int (1)' /;
my $any = /^ "Cannot modify an immutable 'Any' type object" /;
my $step = /^ 'Cannot resolve caller ' \w+ ':<' ['++' | '--'] '>(Int:D)' /;

{
    my $o = Value-Hash.new(h => {x => 1});
    refused { $o<x> = 6 }, $int, '= on an existing element';
    refused { $o<y> = 6 }, $any, '= on an absent one';
    refused { $o<x y> = 6, 7 }, $int, '= on a slice';
    refused { $o<x> += 6 }, $int, '+=';
    refused { $o<x> ~= 'a' }, $int, '~=';
    refused { $o<x>++ }, $step, 'postfix ++';
    refused { $o<x>-- }, $step, 'postfix --';
    refused { ++$o<x> }, $step, 'prefix ++';
    $o<x> //= 6;
    is $o.h, {x => 1}, '//= of a defined element stores nothing';
    refused { $o<y> //= 6 }, $any, '//= of an undefined one';
    is-deeply $o.h, {x => 1}, 'the hash is as it was';
    throws-like { $o<x> = 6 }, X::Assignment::RO, 'the exception type';
}

{
    my $o = Value-List.new(l => [1, 2]);
    refused { $o[0] = 6 }, $int, 'AT-POS: =';
    refused { $o[5] = 6 }, $any, 'AT-POS: = past the end';
    refused { $o[0] += 6 }, $int, 'AT-POS: +=';
    refused { $o[0]++ }, $step, 'AT-POS: ++';
    is-deeply $o.l, [1, 2], 'the array is as it was';
}

{
    my class Holder { has $.inner }
    my $h = Holder.new(inner => Value-Hash.new(h => {x => 1}));
    refused { $h.inner<x> = 6 }, $int, 'an object from an accessor';
    my @a = Value-Hash.new(h => {x => 1}),;
    refused { @a[0]<x> = 6 }, $int, 'an object in an array';
    isa-ok @a[0], Value-Hash, 'the object is still in the array';
    my %h = o => Value-List.new(l => [1, 2]);
    refused { %h<o>[0] = 6 }, $int, 'an object in a hash';
    isa-ok %h<o>, Value-List, 'the object is still in the hash';
}

{
    my role Five { method AT-KEY($k) { 1 } }
    my class With-Role does Five { }
    my $o = With-Role.new;
    refused { $o<x> = 6 }, $int, 'an AT-KEY from a role';
    my class Attribute { has $.x is rw = 1; method AT-KEY($k) { $!x } }
    my $p = Attribute.new;
    refused { $p<x> = 6 }, $int, 'an AT-KEY that returns an attribute';
    is $p.x, 1, 'the attribute is as it was';
}

{
    my $o = Rw-Hash.new(h => {x => 1});
    $o<x> = 6;
    $o<y> = 7;
    $o<x>++;
    $o<z>++;
    $o<y> += 3;
    is-deeply $o.h, {x => 7, y => 10, z => 1}, 'is rw: every store reaches the hash';
    is $o<x>--, 7, 'is rw: postfix -- returns the old value';
    is --$o<x>, 5, 'is rw: prefix -- returns the new one';
}

{
    my $o = Raw-Hash.new(h => {x => 1});
    $o<x> += 6;
    $o<y>++;
    is-deeply $o.h, {x => 7, y => 1}, 'is raw: every store reaches the hash';
    my $l = ReturnRw-List.new(l => [1]);
    $l[0] = 6;
    $l[1] = 7;
    is-deeply $l.l, [6, 7], 'return-rw: every store reaches the array';
}

{
    my class Assigns { has %.h; method AT-KEY($k) { %!h{$k} }; method ASSIGN-KEY($k, $v) { %!h{$k} = $v } }
    my $o = Assigns.new(h => {x => 1});
    $o<x> = 6;
    is $o.h<x>, 6, 'an ASSIGN-KEY stores';
    my class Delegates { has %.h handles <AT-KEY> }
    my $d = Delegates.new(h => {x => 1});
    $d<x> = 6;
    $d<y> = 7;
    is-deeply $d.h, {x => 6, y => 7}, 'handles <AT-KEY> stores';
}

{
    my $o = Value-List.new(l => [[1, 2], [3, 4]]);
    $o[0][1] = 9;
    is-deeply $o.l, [[1, 9], [3, 4]], 'a store into a container element';
    $o[0][1]++;
    $o[0][1] += 5;
    is-deeply $o.l, [[1, 15], [3, 4]], 'and a step of one';
    $o[1;0] = 8;
    is-deeply $o.l, [[1, 15], [8, 4]], 'and a multi-dimensional subscript';
    $o[0].push(3);
    is $o.l[0].elems, 3, 'and a method that changes it';
}

{
    my class Point { has $.x is rw = 1 }
    my $calls = 0;
    my class Points { has @.p; method AT-POS($i) { $calls++; @!p[$i] } }
    my $o = Points.new(p => [Point.new, Point.new]);
    $o[0].x = 5;
    is $o.p[0].x, 5, 'an attribute of an element';
    is $calls, 1, 'one AT-POS call';
    my @a = $o,;
    @a[0][1].x = 6;
    is $o.p[1].x, 6, 'an attribute of an element of an object in an array';
}

{
    my class Whole { has @.l = 1, 2; method AT-KEY($k) { @!l } }
    my $o = Whole.new;
    $o<any> = 3, 4, 5;
    is-deeply $o.l, [3, 4, 5], 'a method that returns an Array: the Array takes the list';
}

is EVAL('my class E { method AT-KEY($k) { my $z = 1; $z } }; my $o = E.new; try { $o<b> = 2 }; $!.^name'),
    'X::Assignment::RO', 'an AT-KEY that returns its own variable';
