use Test;

# `&!cb(...)` runs the closure in the object's own attribute. Each shape is
# called repeatedly, so that whatever the call site remembers is used.

plan 28;

sub three(&call) { (call() for ^3).join('|') }

class C {
    has &!cb;
    submethod BUILD(:&!cb) { }
    method go($x) { &!cb($x) }
    method none { &!cb() }
    method two($a, $b) { &!cb($a, $b) }
    method named($x) { &!cb(:$x) }
    method slip(*@a) { &!cb(|@a) }
    method swap(&new) { &!cb = &new }
    method rw-arg($v is copy) { &!cb($v); $v }
    method nested($x) { &!cb(&!cb($x)) }
    method in-block($x) { (1..2).map({ &!cb($x + $_) }).join(',') }
    method after-return($x) { my $r = &!cb($x); "after $r" }
}

is three({ C.new(cb => { $_ + 1 }).go(1) }), '2|2|2', 'a bare block';
is three({ C.new(cb => -> $x { $x * 2 }).go(4) }), '8|8|8', 'a pointy block';
is three({ C.new(cb => * + 5).go(4) }), '9|9|9', 'a WhateverCode';
is three({ C.new(cb => sub ($x) { return $x ~ '!' }).go('a') }), 'a!|a!|a!', 'an anonymous sub';
sub named-one($x) { "n$x" }
is three({ C.new(cb => &named-one).go(3) }), 'n3|n3|n3', 'a named sub';
is three({ C.new(cb => &uc).go('ab') }), 'AB|AB|AB', 'a built-in routine';
is three({ C.new(cb => { 42 }).none }), '42|42|42', 'no arguments';
is three({ C.new(cb => -> $a, $b { $a - $b }).two(5, 3) }), '2|2|2', 'two arguments';
is three({ C.new(cb => &infix:<+>).two(5, 3) }), '8|8|8', 'an operator';
is three({ C.new(cb => -> :$x { "x=$x" }).named(7) }), 'x=7|x=7|x=7', 'a named argument';
is three({ C.new(cb => -> $a, $b { "$a$b" }).slip('p', 'q') }), 'pq|pq|pq', 'a slip';
is C.new(cb => { $_ * 3 }).nested(2), 18, 'a call as the argument';
is C.new(cb => { $_ * 3 }).in-block(2), '9,12', 'called in a block';
is C.new(cb => { $_ * 3 }).after-return(2), 'after 6', 'the method goes on after the call';

my $total = 0;
my $adder = C.new(cb => -> $x { $total += $x });
$adder.go($_) for 1..4;
is $total, 10, 'the closure writes the variable it captured';

is C.new(cb => -> $x is rw { $x++ }).rw-arg(5), 6, 'an `is rw` parameter writes the variable';
is C.new(cb => { $_++ }).rw-arg(5), 6, 'the topic of a block is the variable';

my $swapped = C.new(cb => { 'old' });
is $swapped.go(1), 'old', 'the first closure';
$swapped.swap({ 'new' });
is $swapped.go(1), 'new', 'the closure assigned later';

is (C.new(cb => { "a$_" }), C.new(cb => { "b$_" }), C.new(cb => &named-one)).map(*.go(1)).join(' '),
    'a1 b1 n1', 'each object calls its own closure';

multi sub mm(Int $x) { 'int' }
multi sub mm(Str $x) { 'str' }
my $m = C.new(cb => &mm);
is ($m.go(1), $m.go('a'), $m.go(1)).join(' '), 'int str int', 'a multi dispatches';

dies-ok { C.new(cb => -> Int $x { $x }).go('a') }, 'a refused argument dies';
dies-ok { C.new(cb => -> $x { $x }).none }, 'a missing argument dies';

sub returns-out { C.new(cb => -> $x { return "out$x" }).go(1); 'not reached' }
is returns-out(), 'out1', '`return` in the closure leaves the routine that made it';

sub wrapped-one($x) { "w$x" }
my $w = C.new(cb => &wrapped-one);
&wrapped-one.wrap(-> $x { "[{ callsame }]" });
is $w.go(1), '[w1]', 'a wrapped sub runs its wrapper';

role R {
    has &.rc;
    method rgo($x) { &!rc($x) }
}
class D does R { }
is three({ D.new(rc => { $_ ~ 'r' }).rgo('x') }), 'xr|xr|xr', 'an attribute of a role';

class Outer {
    has &.cb;
    method go($x) { &!cb($x) }
}
class Inner {
    has &.cb;
    method go($o) { $o.go('i') ~ &!cb('o') }
}
is Inner.new(cb => { "in-$_" }).go(Outer.new(cb => { "out-$_" })), 'out-iin-o',
    'the caller object has an attribute of the same name';

class Unset { has &!cb; method go { &!cb(1) } }
dies-ok { Unset.new.go }, 'an attribute that is not set';
