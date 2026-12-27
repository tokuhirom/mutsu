# `%h.kv`, `%h.values`, `%h.pairs` and friends hand out the containers of the
# hash's values. Reads and stores afterwards keep meaning the same.
use Test;

plan 47;

# Reads and stores after a loop over .kv.
my %h = a => 1, b => 2, c => 3;
my $sum = 0;
for %h.kv -> $k, $v { $sum += $v }
is $sum, 6, 'the loop';
%h<a> = 10;
is %h<a>, 10, 'a store after it';
%h<a>++;
++%h<a>;
%h<b>--;
%h<c> += 5;
is-deeply %h, { a => 12, b => 1, c => 8 }, 'steps';
is (%h<a>++, --%h<a>).join(' '), '12 12', 'values of the steps';
for ^50 -> $i { %h<a> = $i; %h{"k$i"} = $i; %h{$i} = $i }
is %h<a>, 49, 'a store in a loop';
is %h.elems, 103, 'new keys next to it';

# What was handed out is the element.
{
    my %g = a => 1, b => 2;
    my @pairs = %g.pairs.sort;
    my $values = %g.values;
    my $r := %g<a>;
    %g<a> = 5;
    is @pairs[0].value, 5, 'a kept Pair sees the store';
    is $r, 5, 'a bound variable sees the store';
    is $values.sort.join(' '), '2 5', 'kept values see the store';
    $r = 6;
    is %g<a>, 6, 'a store through the variable';
    @pairs[0].value = 7;
    is %g<a>, 7, 'a store through the Pair';
    %g<a>++;
    is $r, 8, 'the variable sees a step';
    is %g<a> + %g<b>, 10, 'reads';
    %g<a>:delete;
    %g<a> = 1;
    is $r, 8, 'a deleted element is no longer shared';
    is %g<a>, 1, 'and the new one is its own';
    my %copy = %g;
    %copy<b> = 100;
    is %g<b>, 2, 'a copy has its own elements';
}

# Values of every kind.
{
    my %g = a => 1, b => 2;
    my $n = %g.values.elems;
    %g<a> = 'text';
    is %g<a>, 'text', 'a Str';
    %g<a> = 1.5;
    is %g<a>, 1.5, 'a Rat';
    %g<a> = [1, 2];
    is %g<a>.elems, 2, 'an Array';
    %g<a>.push(3);
    is-deeply %g<a>, $[1, 2, 3], '... kept as one';
    is (%g<a>,).flat.elems, 1, '... itemized';
    my @src = 1, 2;
    %g<a> = @src;
    @src.push(3);
    is %g<a>.elems, 3, 'a stored array is the array';
    %g<a> = (1, 2);
    is-deeply %g<a>, $(1, 2), 'a List';
    %g<a> = { x => 1 };
    is %g<a><x>, 1, 'a Hash';
    %g<a><x> = 2;
    is %g<a><x>, 2, '... stored into';
    %g<a> = Nil;
    ok %g<a> === Any, 'Nil resets';
    %g<a> = Int;
    ok %g<a> === Int, 'a type object';
    %g<a>++;
    is %g<a>, 1, '... stepped';
    %g<a> = 'az';
    %g<a>++;
    is %g<a>, 'ba', 'a string stepped';
    %g<b> = 9223372036854775807;
    %g<b>++;
    is %g<b>, 9223372036854775808, 'a step past 64 bits';
}

# Rules of the hash stay in force.
{
    my Int %t = a => 1, b => 2;
    my $n = %t.values.elems;
    %t<a> = 3;
    is %t<a>, 3, 'typed: a store';
    throws-like { %t<a> = 'x' }, X::TypeCheck::Assignment, 'typed: a wrong value';
    is %t<a>, 3, '... leaves the element';
    %t<a> = Nil;
    ok %t<a> === Int, 'typed: Nil';

    my %d is default(7) = a => 1;
    my $m = %d.values.elems;
    %d<a> = Nil;
    is %d<a>, 7, 'is default: Nil';
    is %d<zz>, 7, 'is default: a miss';

    my %m := Map.new('a', 1);
    my $q = %m.values.elems;
    dies-ok { %m<a> = 2 }, 'a Map stays immutable';
}

# An element bound to something with rules of its own.
{
    my %g = a => 1, b => 2;
    my $got = 0;
    %g<a> := Proxy.new(FETCH => { 42 }, STORE => -> $, $v { $got = $v });
    %g<a> = 5;
    is $got, 5, 'a Proxy gets the store';
    is %g<a>, 42, '... and answers the read';
    my Int $typed = 3;
    %g<b> := $typed;
    throws-like { %g<b> = 'x' }, X::TypeCheck::Assignment, 'a typed variable refuses';
    %g<b> = 4;
    is $typed, 4, '... and takes its type';
    %g<c> := 5;
    dies-ok { %g<c> = 6 }, 'a bound value is readonly';
    is %g<c>, 5, '... and stays';
}

# In a sub, a closure and an attribute.
{
    class C { has %.h; method go { for %!h.kv -> $k, $v { }; %!h<a> = 2; %!h<a>++; %!h<a> } }
    is C.new(h => { a => 1 }).go, 3, 'a private attribute';
    my %g = a => 1;
    my &f = { for %g.kv -> $k, $v { }; %g<a> = 2; %g<a>++; %g<a> };
    f() for ^50;
    is %g<a>, 3, 'a captured hash';
}

is %h.values.grep(* == 49).elems, 3, 'the values at last';
is %h<nope>:exists, False, 'no key was made by a read';
