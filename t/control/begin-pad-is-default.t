use Test;

plan 7;

# A scalar declared with `is default(...)` of a literal is a unit-pad (or
# scope) container in its static state: a parse-time BEGIN sees the default
# (its initializer runs at run time), `Nil` restores it, and a type checks it
# (ADR-20414 B1). Before, the trait was a prologue effect that held every
# later BEGIN of the unit in the BEGIN-time prologue, and a nested BEGIN saw
# the run-time initializer's value.

my $d is default(3) = 5;
my Int $e is default(7);
my ($seen, $reset, $nested, $refused);
BEGIN { $seen = $d; $e = 1; $e = Nil; $reset = $e }
is $seen, 3, 'a BEGIN sees the default, not the initializer';
is $reset, 7, 'Nil restores the default of a typed scalar';
is $d, 5, 'the initializer runs at run time';
is $e, 7, 'the BEGIN left the default';

{ my $n is default(4) = 9; BEGIN $nested = $n }
is $nested, 4, 'a nested BEGIN sees the default of its scope';

BEGIN { $refused = (try { $e = 'x'; 1 }) // 'refused' }
is $refused, 'refused', 'the type still checks a BEGIN assignment';

my $later;
BEGIN $later = 'parse';
is $later, 'parse', 'a later BEGIN still runs';
