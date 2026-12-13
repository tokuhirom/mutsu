use Test;

# A compound declaration under a conditional modifier declares the variable
# whatever the condition is; only the assignment is gated, as for
# `my $x = 1 if COND`. Rakudo 2026.11 agrees on every case.

plan 9;

{ my $y += 1 if 0;          is $y.raku, 'Any', 'if false: declared, not assigned' }
{ my $y += 1 if 1;          is $y, 1, 'if true: assigned' }
{ my $y ~= 'a' unless 1;    is $y.raku, 'Any', 'unless true: declared, not assigned' }
{ my Int $y += 1 if 0;      is $y.raku, 'Int', 'a typed declaration keeps its type object' }
{ my $y min= 3 if 0;        is $y.raku, 'Any', 'a word compound operator' }
{ my $y += 5 without 1;     is $y.raku, 'Any', 'without a defined topic: not assigned' }
{ my $y += 5 with 1;        is $y, 5, 'with a defined topic: assigned' }

# Under `for` as well, the declaration runs once before the loop.
{ my $y += $_ if $_ > 1 for 1..4; is $y, 9, 'if inside for accumulates' }
{ my $y += $_ if True for 1..4;   is $y, 10, 'an always-true condition inside for' }
