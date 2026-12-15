use Test;

# A capture parameter only takes what the parameters before it leave: those
# still have to bind for `~~ Signature` to match. ProblemSolver picks the
# constraints to run with `%values ~~ $signature` for `-> :$A!, :$B!, | { }`.
plan 7;

my %only-a = A => 1;
nok %only-a ~~ :(:$A!, :$B!, |), 'a missing required named fails before |';
ok (A => 1, B => 2).hash ~~ :(:$A!, :$B!, |), 'all required nameds present';
nok \(1) ~~ :($a, $b, |c), 'a missing positional fails before |c';
ok \(1, 2, 3) ~~ :($a, $b, |c), 'extra positionals go to |c';
ok \(1, :x) ~~ :(|c), 'a lone capture takes anything';
nok \('a') ~~ :(Int $a, |c), 'a type mismatch before |c fails';

my &constraint = EVAL '-> :$A!, :$B!, | { $A + $B == 10 }';
nok %only-a ~~ &constraint.signature, 'an EVAL-built constraint signature too';
