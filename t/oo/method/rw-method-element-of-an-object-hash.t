use Test;

# An element of an object-hash attribute that an `is rw` method hands out
# (#24459), and a `temp` / `let` of an object-hash element (#24458).

plan 24;

my class K {}
my $k = K.new;

my class C {
    has %!d{Any};
    has @!a;
    has %!s;
    has Int @!i;
    has %!t{Int};
    method at($x) is rw { %!d{$x} }
    method ap($x) is rw { @!a[$x] }
    method s($x)  is rw { return-rw %!s{$x} }
    method i($x)  is rw { @!i[$x] }
    method t($x)  is rw { %!t{$x} }
    method d-keys { %!d.keys.List }
    method all { @!a.raku, %!s.raku, @!i.raku, %!t.raku }
}
my class D is C { }

{
    my $c = C.new;
    $c.at($k) = 5;
    is $c.at($k), 5, 'an object key finds the entry again';
    $c.at($k) += 2;
    is $c.at($k), 7, 'and in a compound assignment';
    ok $c.d-keys[0] === $k, 'the key is the object';
    is $c.d-keys.elems, 1, 'one entry was made';

    $c.ap(1) = 3;
    $c.s('x') = 1;
    $c.i(1) = 5;
    $c.t(3) = 8;
    is-deeply $c.all[0], '[Any, 3]', 'an array attribute';
    is-deeply $c.all[1], '{:x(1)}', 'a plain hash attribute';
    throws-like { $c.i(0) = 'x' }, X::TypeCheck::Assignment, 'the element type is checked';
    throws-like { $c.t('x') = 1 }, X::TypeCheck::Binding::Parameter, 'the key type is checked';
    throws-like { $c.ap(-1) = 1 }, X::OutOfRange, 'a position below zero';
    $c.ap(1) = Nil;
    is-deeply $c.ap(1), Any, 'Nil resets the element';

    my $d = D.new;
    $d.C::at($k) = 10;
    is $d.at($k), 10, 'through a qualified call';
    $d.C::ap(0) = 2;
    is $d.ap(0), 2, 'also of an array element';

    my @l = C.new;
    @l[0].at($k) = 3;
    is @l[0].at($k), 3, 'on an invocant that is an element';
}

{
    my class O { has %!d{Any}; method AT-KEY($x) is rw { %!d{$x} } }
    my $o = O.new;
    $o{$k} = 4;
    is $o{$k}, 4, 'an `is rw` AT-KEY';
}

{
    my %h{Any};
    %h{$k} = 1;
    { temp %h{$k} = 3; is %h{$k}, 3, 'temp sets the element of an object hash' }
    is %h{$k}, 1, 'and its old value comes back';
    is %h.elems, 1, 'no second entry';
    ok %h.keys[0] === $k, 'the key is still the object';
    { let %h{$k} = 4; Nil }
    is %h{$k}, 1, 'let restores it too';
}

{
    my %h{Int};
    %h{2} = 5;
    { temp %h{2}; %h{2} = 8; is %h{2}, 8, 'temp without an assignment' }
    is %h{2}, 5, 'the value of an Int key comes back';
    is-deeply %h.keys.List, (2,), 'the key is an Int';
    { temp %h{3} = 1; is %h{3}, 1, 'temp of a missing entry' }
    ok %h{3}:exists && !%h{3}.defined, 'which stays, undefined';
}
