use Test;

# `$l[i]` on an itemized List (a `$` variable or parameter holding a List)
# reads exactly like the List itself, including the edge cases the general
# subscript path answers: a hole, a miss, a bound container and a Failure.

plan 16;

my $x = 10;
my $l = (1, Any, 3, $x);

is $l[0], 1, 'present element';
ok $l[1] === Any, 'a stored type object reads back as itself';
ok $l[9] === Nil, 'past the end of an itemized List is Nil';
nok $l[9].defined, 'the miss is undefined';
my $neg = -1;
isa-ok $l[$neg], Failure, 'a negative index is a Failure';
is $l[3], 10, 'an element bound to a variable reads its value';
$x = 11;
is $l[3], 11, 'and follows a later write to that variable';
is $l[*-1], 11, 'a WhateverCode index';
is $l[1..2].elems, 2, 'a range slice';

sub at(@a, $i) { my $item = @a.List; $item[$i] }
is at([7, 8, 9], 2), 9, 'a `$` holding a List made in a routine';

# A pointy-block parameter bound to the List the previous step returned
# (the shape of a functional `reduce` over a state tuple).
my $state = reduce -> $A, $j { ($A[1], $A[0] + $j) }, (0, 0), |^5;
is-deeply $state, (4, 6), 'reduce over a List accumulator';

my $swapped = -> $A { ($A[2], $A[1], $A[0]) }((1, 2, 3));
is-deeply $swapped, (3, 2, 1), 'a List built from a List parameter';

# The raw element of a List keeps the container it holds, so a bind through
# it aliases the variable, while a bare value stays read-only.
my $y = 1;
my $pair = ($y, 2);
my $r := $pair[0];
$r = 5;
is $y, 5, 'binding a List element that holds a container aliases it';
throws-like { my $c := (5, 6)[0]; $c = 10 }, Exception,
    message => /immutable/, 'binding a bare List element stays read-only';

my $holes = (1, 2);
ok $holes[2] === Nil, 'a miss on a two-element itemized List';
my @arr = 1, 2;
my $ia = @arr.item;
ok $ia[5] === Any, 'an itemized Array still answers Any past the end';
