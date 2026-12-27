use Test;

# A `reduce` step that takes a List apart and returns a new one runs a
# compiled body once it is warm: 300 rounds each, and then the values, the
# containers and the errors that body leaves to the ordinary path.

plan 24;

sub inc($n) { $n + 1 }
sub steps(&f, $init, $n = 300) { reduce &f, $init, |^$n }

is-deeply steps(-> $A, $j { $A[1], $A[2], ($A[0] + $j) mod 1000 }, (1, 2, 3)),
    (851, 952, 53), 'elements handed on, and mod';
is-deeply steps(-> $A, $j { $A[2], inc($A[0]), $A[1] }, (0, 0, 0)), (100, 100, 100),
    'an element as the argument of a sub';
is-deeply steps(-> $A, $j { $A[1], (* + * - *)(|$A[0..2]) mod 97, $A[0] }, (5, 1, 2)),
    (49, 45, 46), 'three elements slipped into a WhateverCode';
is-deeply steps(-> $A, $j { $A[0] + (BEGIN [* + *, { $^a - $^b }])[$j mod 2](|$A[1..2]), $A[2], $A[1] },
    (0, 7, 3)), (900, 7, 3), 'the code out of a BEGIN array';

sub begin-once($A, $j) { $A[0] + (BEGIN { [10, 20] })[$j mod 2], $A[1] }
is-deeply steps(&begin-once, (0, 0)), (4500, 0), 'a BEGIN value in a sub';

# Not machine integers.
is-deeply steps(-> $A, $j { $A[1], $A[0] ~ 'x' }, ('a', 'b'), 4), ('axx', 'bxx'), 'strings';
is-deeply steps(-> $A, $j { $A[1], $A[0] * 3 }, (1, 1)), (3 ** 150, 3 ** 150), 'big integers';
is-deeply steps(-> $A, $j { $A[1], $A[0] + 0.5 }, (0, 0)), (75.0, 75.0), 'rationals';
is-deeply steps(-> $A, $j { $A[0] - 7 mod 5, $A[1] }, (0, 1)),
    steps(-> $A, $j { $A[0] - 2, $A[1] }, (0, 1)), 'mod binds tighter than -';
is-deeply (-7, 7, -8).map({ $_ mod 4 }).List, (1, 3, 0), 'mod is floored';

# Lists the body does not take apart itself.
my ($x, $y) = 1, 2;
my &swap = -> $A, $j { $A[1], $A[0] };
is-deeply steps(&swap, (1, 2)), (1, 2), 'warm';
{
    my $r = swap(($x, $y), 0);
    $x = 10;
    is-deeply $r.map(*.Int).List.elems, 2, 'a list of variables';
}
is-deeply swap([1, 2], 0), (2, 1), 'an Array';
is-deeply swap((1, 2).Seq.cache, 0), (2, 1), 'a cached Seq';
is-deeply swap((1, (2, 3)), 0), ((2, 3), 1), 'a nested list stays one element';
is-deeply swap((1, $[2, 3]), 0), ($[2, 3], 1), 'an itemized Array stays one element';
is-deeply swap((1, 2) xx 2, 0), ((1, 2), (1, 2)), 'lists of a Seq';
is swap((1,), 0).elems, 2, 'an element past the end';
is-deeply swap((1, (a => 2)), 0), ((a => 2), 1), 'a Pair';

# What is slipped, and into what.
my &call = -> $f, $A { $f.(|$A[1..2]) };
call(* + *, (0, 1, 2)) for ^300;
is call(-> $a, $b { "$a-$b" }, (0, 'p', 'q')), 'p-q', 'a block with a string';
my @log;
is call(-> $a, $b { @log.push($a); $b }, (0, 1, 2)), 2, 'a block with an effect';
is-deeply @log, [1], '... that happens once';
throws-like { call(-> $a, $b { die 'no' }, (0, 1, 2)) }, X::AdHoc, message => 'no', 'a block that dies';
is call(-> $a, $b { $a.key }, (0, (k => 1), 2)), 'k', 'a Pair is slipped by position';
