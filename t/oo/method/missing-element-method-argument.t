use Test;

# A nested element that does not exist, as an argument that a method binds by
# its container: the first write creates the levels on the way (#24916).

plan 40;

class A {
    has %.h;
    has $.s is rw;
    method set($x is rw) { $x = 3 }
    method raw(\x)       { x = 4 }
    method look($x is rw) { $x.defined }
    method value($x)     { $x.defined }
    method second($v, $x is rw) { $x = $v }
    method capture(|c)   { c[0] = 5 }
    method named(:$x! is rw) { $x = 6 }
    method named-raw(:$x! is raw) { $x = 7 }
    method push-to($x is rw) { $x.push(8) }
    multi method pick(Int $x)   { 'Int' }
    multi method pick($x is rw) { $x = 9; 'rw' }
    method deeper($x is rw) { self.set($x<k>[1]) }
    method attribute()  { self.set(%!h<a><b>); %!h }
    method scalar-attribute() { self.set($!s<a>[1]); $!s }
    method !hidden($x is rw) { $x = 10 }
    method private(%h)  { self!hidden(%h<a><b>) }
    method CALL-ME($x is rw) { $x = 11 }
}

{
    my %h;
    A.set(%h<a><b>);
    is-deeply %h, { a => { b => 3 } }, 'a hash in a hash, `is rw`';
    A.raw(%h<a><c>);
    is-deeply %h<a>, { b => 3, c => 4 }, 'a level that exists, a raw parameter';
    A.set(%h<l>[2]);
    is %h<l>.elems, 3, 'an array in a hash';
    A.set(%h<x><y><z>);
    is-deeply %h<x>, { y => { z => 3 } }, 'three levels';
    A.set: %h<colon><b>;
    is %h<colon><b>, 3, 'the colon form';
    A.set((%h<paren><b>));
    is %h<paren><b>, 3, 'in parentheses';
    A.new.set(%h<new><b>);
    is %h<new><b>, 3, 'an invocant that is an expression';
    A.?set(%h<maybe><b>);
    is %h<maybe><b>, 3, 'with .?';
}

{
    my %h;
    nok A.look(%h<a><b>), 'a parameter that is only read';
    is-deeply %h, {}, '... creates nothing';
    nok A.value(%h<a><b>), 'a parameter that takes a value';
    is-deeply %h, {}, '... creates nothing';
}

{
    my $s;
    A.set($s<a><b>);
    is-deeply $s, { a => { b => 3 } }, 'a scalar that holds nothing';
    my @a;
    A.raw(@a[1][2]);
    is-deeply @a[1][2], 4, 'arrays';
    my %typed{Int};
    A.set(%typed{1}<b>);
    is %typed{1}<b>, 3, 'an object hash';
    $_ = my %;
    A.set(.<a><b>);
    is .<a><b>, 3, 'the topic';
    is-deeply A.new.attribute, { a => { b => 3 } }, 'a hash attribute';
    is A.new.scalar-attribute<a>[1], 3, 'a scalar attribute';
}

{
    my %h;
    my $k = 'z';
    my $i = 1;
    A.set(%h{$k}{$k});
    is %h<z><z>, 3, 'variables as keys';
    A.set(%h<l>[$i + 1][$i - 1]);
    is %h<l>[2][0], 3, 'sums as indices';
    my $calls = 0;
    my sub key { $calls++; 'called' }
    A.set(%h{key()}<b>);
    is %h<called><b>, 3, 'a call as a key';
    is $calls, 1, '... runs once';
    my @a;
    A.set(@a[*-0][1]);
    is @a[0][1], 3, 'a WhateverCode as an index';
    my &c = { A.set(%h<captured>{$^key}) };
    c('one');
    is %h<captured><one>, 3, 'a captured variable';
    A.set(%h<loop>{$_}) for ^3;
    is %h<loop>.elems, 3, 'in a loop';
}

{
    my %h;
    A.second(2, %h<a><b>);
    A.second(|(2,), %h<slip><b>);
    is-deeply %h, { a => { b => 2 }, slip => { b => 2 } }, 'after another argument, or a slip';
    A.capture(%h<c><b>);
    is %h<c><b>, 5, 'a capture';
    is A.pick(%h<m><b>), 'rw', 'a multi picks the candidate that takes a container';
    A.deeper(%h<d><b>);
    is %h<d><b><k>[1], 3, 'handed on to another method';
    A.push-to(%h<p><b>);
    is-deeply %h<p><b>, [8], 'a method that creates the array';
    A.private(%h);
    is %h<a><b>, 10, 'a private method';
    my $name = 'set';
    A."$name"(%h<n><b>);
    A.new()(%h<o><b>);
    is-deeply (%h<n><b>, %h<o><b>), (3, 11), 'a method named at run time, and CALL-ME';
}

{
    my %h;
    A.named(x => %h<a>);
    A.named(:x(%h<b><c>));
    A.named-raw(x => %h<d>[0]);
    is-deeply %h, { a => 6, b => { c => 6 }, d => [7] }, 'named parameters of a method';
    my sub f(:$x! is rw) { $x = 1 }
    f(x => %h<f><g>);
    is %h<f><g>, 1, '... and of a sub';
}

class B {
    has $.s;
    has $!t;
    method set($x is rw) { $x = 3 }
    method argument() { self.set($!s<a>); $!s }
    method read($x)   { $x.defined }
    method only-read() { self.read($!s<a><b>); $!s.defined }
    method bound()    { my $x := $!s<a><b>; my $before = $!s.defined; $x = 4; ($before, $!s) }
    method indexed()  { my $x := $!t[1]; $x = 5; $!t }
    method topic()    { given $!s<a><b> { $_ = 6 }; $!s }
    method to-sub()   { my sub f(:$x! is rw) { $x = 7 }; f(x => $!s<a>); $!s }
}

is-deeply B.new.argument, { a => 3 }, 'an element of an attribute that holds nothing';
nok B.new.only-read, '... which a value parameter leaves alone';
is-deeply B.new.bound, (False, { a => { b => 4 } }), '... bound to a variable';
is-deeply B.new.indexed[1], 5, '... of an array';
is-deeply B.new.topic, { a => { b => 6 } }, '... as a topic';
is-deeply B.new.to-sub, { a => 7 }, '... as a named argument';
