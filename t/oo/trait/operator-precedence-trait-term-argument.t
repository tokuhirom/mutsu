use Test;

# A precedence trait whose argument is a term naming an operator routine
# (`is tighter(T)` with `my constant T = &infix:<*>`, `is tighter($t)` with
# `BEGIN my $t = ...`) relates the operator to that routine, as when the
# operator is spelled out (#21262). Expected answers are rakudo 2026.11's.

plan 5;

my constant T = &infix:<*>;
sub infix:<pp>($a, $b) is tighter(T) { $a ~ $b }
is 2 * 3 pp 4, 68, 'is tighter(CONSTANT)';

BEGIN my $t = &infix:<*>;
sub infix:<qq>($a, $b) is tighter($t) { $a ~ $b }
is 2 * 3 qq 4, 68, 'is tighter($begin-variable)';

my constant L = &infix:<+>;
sub infix:<ll>($a, $b) is looser(L) { $a ~ $b }
is 1 + 2 ll 3, 33, 'is looser(CONSTANT)';

my constant E = &infix:<+>;
sub infix:<ee>($a, $b) is equiv(E) { $a ~ $b }
is 1 ee 2 + 3, 15, 'is equiv(CONSTANT)';

sub infix:<rr>($a, $b) is tighter(&infix:<*>) { $a ~ $b }
is 2 * 3 rr 4, 68, 'an operator spelled out still works';
