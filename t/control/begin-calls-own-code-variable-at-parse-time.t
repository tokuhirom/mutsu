use Test;

plan 4;

# A `BEGIN` that declares a code variable (`my &f = ...`) and calls it by
# name (`f(...)`) runs when the parse reaches it (ADR-20414): the routine is
# the body's own, not one of its unit.

my $u = 1;
my ($a, $b, $c);

BEGIN { my &f = -> \p { p * 2 }; $a = f(21) ~ ',' ~ $u.raku }
is $a, '42,Any', 'it calls its own code variable, at parse time';

BEGIN { my &twice = * * 2; $b = twice 5 }
is $b, 10, 'a listop call of a WhateverCode it holds';

sub g($x) { 'unit' }
BEGIN { { my &g = -> $x { 'inner' } }; $c = g(1) }
is $c, 'unit', 'outside the block declaring it, the unit routine is called';

my &h = -> { 'mainline' };
is h(), 'mainline', 'a unit code variable is untouched';

# vim: expandtab shiftwidth=4
