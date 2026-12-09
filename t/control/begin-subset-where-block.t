use v6;
use Test;

# A subset whose `where` is a bare block that reaches nothing of the unit but
# its own topic is made when the parse reaches it, as one with a WhateverCode
# `where` is (ADR-20414, #20166). A later BEGIN reaches it at parse time. A
# trailing syntax error shows that the BEGIN ran before the parse finished.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('subset P of Int where { $_ > 0 }; BEGIN say 3 ~~ P; 1 +;'), "True\n",
    'a BEGIN checks against a subset with a block where at parse time';
is run-code('subset P of Int where { $_ > 0 }; BEGIN say -3 ~~ P; 1 +;'), "False\n",
    '... both ways';
is run-code('subset E of Int where { .is-prime }; BEGIN say 7 ~~ E; 1 +;'), "True\n",
    'a method on the topic';
is run-code('my $t = 2; subset P of Int where { $_ > $t }; BEGIN say 3 ~~ P; say 3 ~~ P'),
    "True\nTrue\n", 'a block that reaches a unit variable is not made at parse time';

subset Pos of Int where { $_ > 0 };
my $seen = BEGIN Pos;
ok $seen === Pos, 'the subset a BEGIN saw is the one the program sees';
ok 5 ~~ Pos, 'the program checks against it';
nok 0 ~~ Pos, '... both ways';
