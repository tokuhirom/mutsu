use v6;
use Test;

# How often and with what a piece of code is called, and what it accepts.

plan 14;

my $calls = 0;
(1..100).min(:by({ $calls++; $_ }));
is $calls, 100, '.min(:by) reads the key of each value once';
$calls = 0;
(1..100).minmax({ $calls++; -$_ });
is $calls, 100, 'so does .minmax';

is (5 andthen sub { "no argument" }), "no argument", 'a sub without a parameter after andthen';
is (5 andthen sub ($x) { "got $x" }), "got 5", 'one with a parameter';

is { ; }.cando(\(1)).elems, 1, 'a block takes an optional topic';
is { ; }.cando(\()).elems, 1, 'which may be left out';
is { ; }.cando(\(1, 2)).elems, 0, 'but no second argument';
is (-> { }).cando(\(1)).elems, 0, 'a pointy block without a parameter takes none';

my &two = * [~~] 2;
ok two(2), 'a Whatever left of a bracketed smartmatch makes it a WhateverCode';
nok two(3), 'which matches its argument';
my &of-two = 2 [~~] *;
ok of-two(Int), 'a Whatever on the right does so too';

constant @taken = gather { take 1; take 2 };
is-deeply @taken, (1, 2), 'a constant of a gather is the List of what it takes';
is @taken.elems, 2, 'which knows its number of elements';
is @taken[1], 2, 'and its elements';
