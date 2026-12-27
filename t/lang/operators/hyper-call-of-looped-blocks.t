use Test;

# A loop binds its variable to the elements of the array. The blocks in it can
# still be called with `».()`.

plan 3;

my @blocks = { 1 }, { 2 };
.() for @blocks;
is @blocks».(), (1, 2), 'after a loop that called them';

my @adders = -> $x { $x + 1 }, -> $x { $x + 2 };
for @adders -> $adder { $adder(0) }
is @adders».(10), (11, 12), 'with an argument';

my @counters;
for 1, 2 -> $x is copy { @counters.push: { $x++ } }
$_() for @counters;
is @counters».(), (2, 3), 'closures keep their variables';
