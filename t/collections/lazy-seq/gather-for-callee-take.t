use Test;

# A `gather for` over an infinite source whose `take` runs only in a routine
# the loop body calls stays lazy: the pull suspends at the end of the
# iteration (#20844).

plan 9;

sub p($a) { take $a }

is-deeply (gather for 1..* -> $a { p($a) })[^3], (1, 2, 3), 'Int range source';
is-deeply (gather for (1..*).map(* * 2) -> $a { p($a) })[^3], (2, 4, 6), 'lazy Seq source';

my @l = lazy 1..*;
is-deeply (gather for @l -> $a { p($a) })[^3], (1, 2, 3), 'lazy array source';

my $side = 0;
my $s = gather for 1..* -> $a { $side++; p($a); p($a * 10) };
is-deeply $s[^3], (1, 10, 2), 'two callee takes per iteration';
is $side, 2, 'the pull stops after the iteration that reached the limit';

is-deeply (gather for 1..* -> $a { p($a) if $a %% 2 })[^3], (2, 4, 6),
    'iterations without a take do not suspend';

my @a = 1..5;
is-deeply (gather for @a <-> $x { $x *= 2; p($x) })[^2], (2, 4), 'rw loop variable';
is-deeply @a, [2, 4, 3, 4, 5], 'the rw write-back of a suspended iteration is kept';

sub q($n) { for ^$n { take $_ } }
is-deeply (gather for 1..* -> $n { q($n) })[^6], (0, 0, 1, 0, 1, 2),
    'callee with its own loop of takes';
